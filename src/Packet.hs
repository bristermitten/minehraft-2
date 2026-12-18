{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeData #-}

module Packet (
    ConnState (..),
    Receive (..),
    Send (..),
    Incoming (..),
    Handshake (..),
    NextState (..),
    StatusRequest (..),
    PingRequest (..),
    StatusResponse (..),
    PongResponse (..),
    ServerStatus (..),
    LoginSuccess (..),
    getFrame,
    statusResponse,
) where

import Data.Aeson
import Data.Binary
import Data.Binary.Get (getInt64be, getWord16be, isolate)
import Data.Binary.Put (putInt64be)
import Data.UUID
import Packet.Types
import Prelude hiding (get, put)

type data ConnState = Handshaking | Status | Login | Configuration | Play

-- | Packets the server can receive in state @s@.
class Receive (s :: ConnState) where
    data Incoming s
    getIncoming :: VarInt -> Get (Incoming s)

-- | A packet the server can send when in a given state.
class Send p where
    type SendState p :: ConnState

    -- | The packet id followed by the fields.
    putPacket :: p -> Put

-- Handshaking
data NextState = WantsStatus | WantsLogin | WantsTransfer
    deriving (Eq, Show)

data Handshake = Handshake
    { protocolVersion :: VarInt
    , serverAddress :: Text
    , serverPort :: Word16
    , nextState :: NextState
    }
    deriving (Eq, Show)

instance Receive Handshaking where
    newtype Incoming Handshaking = InHandshake Handshake
    getIncoming = \case
        VarInt 0x00 ->
            InHandshake <$> (Handshake <$> get <*> getString 255 <*> getWord16be <*> getNextState)
        packetId -> fail ("unknown handshake packet " <> show packetId)

getNextState :: Get NextState
getNextState =
    getVarInt >>= \case
        1 -> pure WantsStatus
        2 -> pure WantsLogin
        3 -> pure WantsTransfer
        n -> fail ("unknown next state " <> show n)

data StatusRequest = StatusRequest

newtype PingRequest = PingRequest {timestamp :: Int64}

instance Receive Status where
    data Incoming Status = InStatusRequest StatusRequest | InPingRequest PingRequest
    getIncoming = \case
        VarInt 0x00 -> pure (InStatusRequest StatusRequest)
        VarInt 0x01 -> InPingRequest . PingRequest <$> getInt64be
        packetId -> fail ("unknown status packet " <> show packetId)

newtype StatusResponse = StatusResponse McString

data ServerStatus = ServerStatus
    { description :: Text
    , maxPlayers :: Natural
    , onlinePlayers :: Natural
    }

instance ToJSON ServerStatus where
    toJSON status =
        object
            [ "version" .= object ["name" .= ("26.3" :: String), "protocol" .= (777 :: Int)]
            , "players" .= object ["max" .= maxPlayers status, "online" .= onlinePlayers status]
            , "description" .= object ["text" .= description status]
            ]

instance Send StatusResponse where
    type SendState StatusResponse = Status
    putPacket (StatusResponse json) = put (VarInt 0x00) >> putMcString json

statusResponse :: ServerStatus -> Maybe StatusResponse
statusResponse =
    fmap StatusResponse . mcString . decodeUtf8 . Data.Aeson.encode

newtype PongResponse = PongResponse Int64

instance Send PongResponse where
    type SendState PongResponse = Status
    putPacket (PongResponse payload) = put (VarInt 0x01) *> putInt64be payload

instance Receive Login where
    data Incoming Login = LoginStart {loginStartName :: Username, loginStartUUID :: UUID} | LoginAcknowledged deriving Show
    getIncoming = \case
        VarInt 0x00 -> LoginStart <$> get @Username <*> get @UUID
        VarInt 0x03 -> pure LoginAcknowledged
        packetId -> fail ("unknown login packet " <> show packetId)

-- TODO encryption request

data LoginSuccess = LoginSuccess
    { profile :: GameProfile
    , sessionId :: UUID
    }

instance Send LoginSuccess where
    type SendState LoginSuccess = Login

    putPacket (LoginSuccess{..}) = put (VarInt 0x2) *> put profile *> put sessionId



-- | Read a length-prefixed packet, verifying the remaining data is of the given length
getFrame ::
    -- | Given a packet id, parse the packet body
    (VarInt -> Get a) ->
    Get a
getFrame body = do
    len <- getVarInt
    when (len < 1 || len > 0x1fffff) $ fail "bad frame length"
    isolate len (get @VarInt >>= body)