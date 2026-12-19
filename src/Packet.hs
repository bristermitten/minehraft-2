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
    FinishConfiguration (..),
    RegistryData,
    createRegistryData,
    UpdateTags,
    createUpdateTags,
    knownPack,
    KnownPack (..),
    OfferKnownPack (..),
    getFrame,
    statusResponse,
) where

import Data.Aeson
import Data.Binary
import Data.Binary.Get (getInt64be, getRemainingLazyByteString, getWord16be, isolate)
import Data.Binary.Put (putInt64be)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.UUID
import Packet.Types
import Registry
import Tags
import Witch (tryInto)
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

instance Receive Login where
    data Incoming Login = LoginStart {loginStartName :: Username, loginStartUUID :: UUID} | LoginAcknowledged deriving (Show)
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

instance Receive Configuration where
    data Incoming Configuration
        = ConfigurationPluginMessageSB PluginMessage
        | ClientInformation
            { locale :: BoundedText 16
            , viewDistance :: Int8
            , chatMode :: VarInt
            , chatColours :: Bool
            , displayedSkinParts :: Word8
            , mainHand :: VarInt
            , enableTextFiltering :: Bool
            , allowServerListings :: Bool
            , particleStatus :: VarInt
            }
        | KnownPacksReply [KnownPack]
        | AcknowledgeFinishConfiguration
        | UnknownPacket VarInt ByteString
        deriving (Show)
    getIncoming (VarInt 0x2) = ConfigurationPluginMessageSB <$> getPluginMessage
    getIncoming (VarInt 0x3) = pure AcknowledgeFinishConfiguration
    getIncoming (VarInt 0x7) = KnownPacksReply <$> getKnownPacks
    getIncoming (VarInt 0x0) = ClientInformation <$> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get
    getIncoming packetId = UnknownPacket packetId . toStrict <$> getRemainingLazyByteString

data PluginMessage
    = Brand (BoundedText 32767)
    | OtherPM Text ByteString
    deriving (Show)

getPluginMessage :: Get PluginMessage
getPluginMessage = do
    channel <- getString 32767
    case channel of
        "minecraft:brand" -> do
            body <- get @(BoundedText 32767)
            pure (Brand body)
        _ -> do
            body <- toStrict <$> getRemainingLazyByteString
            when (BS.length body > 32767) $ fail "plugin message too large"
            pure (OtherPM channel body)

-- | The entries of one registry.
data RegistryData = RegistryData Identifier (CountedList Identifier)

createRegistryData :: Registry -> Maybe RegistryData
createRegistryData (Registry name entries) = RegistryData name <$> counted entries

instance Send RegistryData where
    type SendState RegistryData = Configuration

    putPacket (RegistryData name entries) = do
        put (VarInt 0x7)
        put name
        putCounted putEntry entries
      where
        putEntry entry = put entry *> put False -- no NBT

newtype UpdateTags
    = UpdateTags
        ( CountedMap
            Identifier
            (CountedList Tag)
        )

data Tag = Tag Identifier (CountedList VarInt)

createUpdateTags :: Map Identifier TagIds -> Maybe UpdateTags
createUpdateTags = fmap UpdateTags . countedMap (counted <=< (traverse tag . Map.toList))
  where
    tag (TagName tagName, ids) = Tag tagName <$> counted (VarInt <$> ids)

instance Send UpdateTags where
    type SendState UpdateTags = Configuration

    putPacket (UpdateTags registries) = do
        put (VarInt 0xE)
        putCountedMap (putCounted putTag) registries
      where
        putTag (Tag id entries) = put id *> putCounted put entries

data KnownPack
    = KnownPack
        -- | namespace
        McString
        -- | id
        McString
        -- | version
        McString
    deriving (Eq, Show)

knownPack :: Text -> Text -> Text -> Maybe KnownPack
knownPack namespace packId version =
    KnownPack <$> mcString namespace <*> mcString packId <*> mcString version

getKnownPacks :: Get [KnownPack]
getKnownPacks = do
    count <- getVarInt
    when (count < 0 || count > 64) $ fail "bad known pack count"
    replicateM count (KnownPack <$> field <*> field <*> field)
  where
    field = getString 32767 >>= maybe (fail "string too long") pure . mcString

newtype OfferKnownPack = OfferKnownPack KnownPack

instance Send OfferKnownPack where
    type SendState OfferKnownPack = Configuration

    putPacket (OfferKnownPack (KnownPack namespace packId version)) = do
        put (VarInt 0xF)
        put (VarInt 1) -- one pack
        traverse_ putMcString [namespace, packId, version]

data FinishConfiguration = FinishConfiguration

instance Send FinishConfiguration where
    type SendState FinishConfiguration = Configuration

    putPacket FinishConfiguration = put (VarInt 0x3)

-- | Read a length-prefixed packet, verifying the remaining data is of the given length
getFrame ::
    -- | Given a packet id, parse the packet body
    (VarInt -> Get a) ->
    Get a
getFrame body = do
    len <- getVarInt
    when (len < 1 || len > 0x1fffff) $ fail "bad frame length"
    isolate len (get @VarInt >>= body)
