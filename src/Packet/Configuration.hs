module Packet.Configuration (
    Configuration,
    Incoming (..),
    KnownPack (..),
    knownPack,
    OfferKnownPack (..),
    UpdateTags,
    createUpdateTags,
    FinishConfiguration (..),
    RegistryData,
    createRegistryData,
) where

import Data.Binary
import Data.Binary.Get (getRemainingLazyByteString)
import Data.Map.Strict qualified as Map
import Packet.Class
import Packet.Types
import Registry
import Tags
import Prelude hiding (get, put)

data Configuration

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
        deriving stock  (Show)
    getIncoming (VarInt 0x2) = ConfigurationPluginMessageSB <$> getPluginMessage
    getIncoming (VarInt 0x3) = pure AcknowledgeFinishConfiguration
    getIncoming (VarInt 0x7) = KnownPacksReply <$> getKnownPacks
    getIncoming (VarInt 0x0) = ClientInformation <$> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get <*> get
    getIncoming packetId = UnknownPacket packetId . toStrict <$> getRemainingLazyByteString

data KnownPack
    = KnownPack
        -- | namespace
        McString
        -- | id
        McString
        -- | version
        McString
    deriving stock  (Eq, Show)

knownPack :: Text -> Text -> Text -> Maybe KnownPack
knownPack namespace packId version =
    KnownPack <$> mcString namespace <*> mcString packId <*> mcString version

getKnownPacks :: Get [KnownPack]
getKnownPacks = do
    count <- getVarIntAsInt
    when (count < 0 || count > 64) $ fail "bad known pack count"
    replicateM count (KnownPack <$> field <*> field <*> field)
  where
    field = getString 32767 >>= maybe (fail "string too long") pure . mcString

newtype UpdateTags
    = UpdateTags
        ( CountedMap
            Identifier
            (CountedList Tag)
        )
    deriving stock (Show)

data Tag = Tag Identifier (CountedList VarInt) deriving stock (Show)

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
        putTag (Tag tagId entries) = put tagId *> putCounted put entries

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
