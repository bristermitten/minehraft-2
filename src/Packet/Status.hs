module Packet.Status (
    Status,
    StatusRequest (..),
    PingRequest (..),
    Incoming (..),
    StatusResponse (..),
    ServerStatus (..),
    statusResponse,
    PongResponse (..),
) where

import Data.Aeson
import Data.Binary (put)
import Data.Binary.Get (getInt64be)
import Data.Binary.Put (putInt64be)
import Packet.Class
import Packet.Types
import Prelude hiding (put)

data Status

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
            , "players" .= object ["max" .= status.maxPlayers, "online" .= status.onlinePlayers]
            , "description" .= object ["text" .= status.description]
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
