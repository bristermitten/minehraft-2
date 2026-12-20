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
    PlayerInputType (..),
    SendLogin (..),
    GameMode (..),
    SyncPlayerPosition (..),
    GameEvent (..),
    SetCenterChunk (..),
    KeepAlive (..),
    DisconnectPlayer (..),
    UnloadChunk (..),
    SystemChat (..),
    SpawnEntity (..),
    PlayerInfoUpdate (..),
    RemoveEntities (..),
    PlayerInfoRemove (..),
    TeleportEntity (..),
    PositionPath (..),
    SetMovementFlag (..),
    SetHeadRotation (..),
    SetEntityMetadata (..),
    Pose (..),
    EntityMetadata (..),
    MetaKey (..),
    MetaEntry (..),
    EntityFlag (..),
) where

import Data.Aeson
import Data.Binary
import Data.Binary.Get (getDoublebe, getFloatbe, getInt64be, getRemainingLazyByteString, getWord16be, isolate)
import Data.Binary.Put (putByteString, putDoublebe, putFloatbe, putInt32be, putInt64be, putWord16be)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.UUID (UUID)
import Packet.Types
import Registry
import Tags
import Witch (unsafeInto)
import World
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
    | -- | not technically vanilla but easy enough to handle
      Register [ByteString]
    | OtherPM Text ByteString
    deriving (Show)

getPluginMessage :: Get PluginMessage
getPluginMessage = do
    channel <- getString 32767
    case channel of
        "minecraft:brand" -> do
            body <- get @(BoundedText 32767)
            pure (Brand body)
        "minecraft:register" -> do
            body <- getRest
            let channels = filter (not . BS.null) $ BS.split 0 body
            pure (Register channels)
        _ -> OtherPM channel <$> getRest
  where
    getRest = do
        body <- toStrict <$> getRemainingLazyByteString
        when (BS.length body > 32767) $ fail "plugin message too large"
        pure body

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
    deriving (Show)

data Tag = Tag Identifier (CountedList VarInt) deriving (Show)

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

data SendLogin = SendLogin
    { entityId :: EntityId
    , hardcore :: Bool
    , dimensionNames :: CountedList Identifier
    , maxPlayers :: VarInt
    , viewDistance :: VarInt
    , simulationDistance :: VarInt
    , reducedDebugInfo :: Bool
    , enableRespawnScreen :: Bool
    , doLimitedCrafting :: Bool
    , dimensionType :: VarInt
    , dimensionName :: Identifier
    , hashedSeed :: Int64
    , gameMode :: GameMode
    , previousGameMode :: Maybe GameMode
    , isDebug :: Bool
    , isFlat :: Bool
    , deathLocation :: Maybe DeathLocation
    , portalCooldown :: VarInt
    , seaLevel :: VarInt
    , onlineMode :: Bool
    , enforcesSecureChat :: Bool
    }

data GameMode
    = Survival
    | Creative
    | Adventure
    | Spectator

gameModeId :: (Num n) => GameMode -> n
gameModeId Survival = 0
gameModeId Creative = 1
gameModeId Adventure = 2
gameModeId Spectator = 3

putGameMode :: GameMode -> Put
putGameMode = put . VarInt . gameModeId

data DeathLocation = DeathLocation
    { dimensionName :: Identifier
    , deathLocation :: Position
    }

instance Binary DeathLocation where
    put (DeathLocation d p) = put d *> put p
    get = DeathLocation <$> get <*> get

instance Send SendLogin where
    type SendState SendLogin = Play

    putPacket (SendLogin{..}) = do
        put (VarInt 0x32)
        put entityId
        put hardcore
        putCounted put dimensionNames
        put maxPlayers
        put viewDistance
        put simulationDistance
        put reducedDebugInfo
        put enableRespawnScreen
        put doLimitedCrafting
        put dimensionType
        put dimensionName
        put hashedSeed
        putGameMode gameMode
        put $ case previousGameMode of
            Nothing -> VarInt 0
            Just gm -> VarInt (gameModeId gm + 1)
        put isDebug
        put isFlat
        case deathLocation of
            Nothing -> put False
            Just deathLocation' -> do
                put True
                put deathLocation'
        put portalCooldown
        put seaLevel
        put onlineMode
        put enforcesSecureChat

data SyncPlayerPosition = SyncPlayerPosition
    { teleportId :: VarInt
    , x :: Double
    , y :: Double
    , z :: Double
    , velX :: Double
    , velY :: Double
    , velZ :: Double
    , yaw :: Float
    , pitch :: Float
    , flags :: [TeleportFlag]
    }

data TeleportFlag
    = RelativeX
    | RelativeY
    | RelativeZ
    | RelativeYaw
    | RelativePitch
    | RelativeVelX
    | RelativeVelY
    | RelativeVelZ
    | Rotate
    deriving (Enum, Bounded)

instance BitMask TeleportFlag where
    type MaskSize TeleportFlag = Int32

    maskId RelativeX = 0x0001
    maskId RelativeY = 0x0002
    maskId RelativeZ = 0x0004
    maskId RelativeYaw = 0x0008
    maskId RelativePitch = 0x0010
    maskId RelativeVelX = 0x0020
    maskId RelativeVelY = 0x0040
    maskId RelativeVelZ = 0x0080
    maskId Rotate = 0x0100

putTeleportFlags :: [TeleportFlag] -> Put
putTeleportFlags = put . toBitMask

instance Send SyncPlayerPosition where
    type SendState SyncPlayerPosition = Play
    putPacket (SyncPlayerPosition{..}) = do
        put (VarInt 0x49)
        put teleportId
        putDoublebe x
        putDoublebe y
        putDoublebe z
        putDoublebe velX
        putDoublebe velY
        putDoublebe velZ
        putFloatbe yaw
        putFloatbe pitch
        putTeleportFlags flags

data GameEvent
    = NoRespawnBlockAvailable
    | BeginRaining
    | EndRaining
    | ChangeGameMode GameMode
    | WinGame
    | DemoEvent
    | PlayArrowHitSound
    | ChangeRainLevel
    | ChangeThunderLevel
    | PlayPufferfishStingSound
    | PlayElderGuardianJumpScare
    | ToggleImmediateRespawn Bool
    | ToggleLimitedCrafting Bool
    | StartWaitingForChunks

instance Send GameEvent where
    type SendState GameEvent = Play

    putPacket gameEvent = do
        put (VarInt 0x27)
        putWord8 eventId
        putFloatbe eventValue
      where
        eventId = case gameEvent of
            NoRespawnBlockAvailable -> 0
            BeginRaining -> 1
            EndRaining -> 2
            ChangeGameMode _ -> 3
            WinGame -> 4
            DemoEvent -> 5
            PlayArrowHitSound -> 6
            ChangeRainLevel -> 7
            ChangeThunderLevel -> 8
            PlayPufferfishStingSound -> 9
            PlayElderGuardianJumpScare -> 10
            ToggleImmediateRespawn _ -> 11
            ToggleLimitedCrafting _ -> 12
            StartWaitingForChunks -> 13

        eventValue = case gameEvent of
            ChangeGameMode gm -> gameModeId gm
            _ -> 0 -- TODO the rest

newtype SetCenterChunk = SetCenterChunk ChunkPos

instance Send SetCenterChunk where
    type SendState SetCenterChunk = Play

    putPacket (SetCenterChunk (ChunkPos{..})) = do
        put (VarInt 0x60)
        put (VarInt x)
        put (VarInt z)

newtype KeepAlive = KeepAlive Int64

instance Send KeepAlive where
    type SendState KeepAlive = Play
    putPacket (KeepAlive value) = put (VarInt 0x2D) *> putInt64be value

data PlayerInputType
    = InputForward
    | InputBackward
    | InputLeft
    | InputRight
    | InputJump
    | InputSneak
    | InputSprint
    deriving (Eq, Show, Enum, Bounded)

instance BitMask PlayerInputType where
    maskId InputForward = 0x01
    maskId InputBackward = 0x2
    maskId InputLeft = 0x4
    maskId InputRight = 0x8
    maskId InputJump = 0x10
    maskId InputSneak = 0x20
    maskId InputSprint = 0x40

data SetMovementFlag = OnGround | PushingAgainstWall deriving (Show, Enum, Bounded, Eq)

instance BitMask SetMovementFlag where
    maskId OnGround = 0x01
    maskId PushingAgainstWall = 0x2

newtype DisconnectPlayer
    = DisconnectPlayer
        Text

instance Send DisconnectPlayer where
    type SendState DisconnectPlayer = Play

    putPacket (DisconnectPlayer message) = do
        let bytes = encodeUtf8 @_ @ByteString (Text.take 16000 message)
        put (VarInt 0x20)
        putWord8 8
        putWord16be (unsafeInto @Word16 (BS.length bytes))
        putByteString bytes

newtype UnloadChunk = UnloadChunk ChunkPos

instance Send UnloadChunk where
    type SendState UnloadChunk = Play

    putPacket (UnloadChunk (ChunkPos{..})) = do
        put (VarInt 0x26)
        putInt32be z
        putInt32be x

data SystemChat = SystemChat Text Bool

instance Send SystemChat where
    type SendState SystemChat = Play

    putPacket (SystemChat contents overlay) = do
        let bytes = encodeUtf8 @_ @ByteString (Text.take 16000 contents)
        put (VarInt 0x7C)
        putWord8 8
        putWord16be (unsafeInto @Word16 (BS.length bytes))
        putByteString bytes
        put overlay

data SpawnEntity = SpawnEntity
    { entityId :: VarInt
    , entityUUID :: UUID
    , entityType :: VarInt
    , x :: Double
    , y :: Double
    , z :: Double
    , velocity :: LpVec3
    , pitch :: Angle
    , yaw :: Angle
    , headYaw :: Angle
    , entityData :: Maybe VarInt -- todo tidy
    }

instance Send SpawnEntity where
    type SendState SpawnEntity = Play

    putPacket (SpawnEntity{..}) = do
        put (VarInt 0x1)
        put entityId
        put entityUUID
        put entityType
        putDoublebe x
        putDoublebe y
        putDoublebe z
        putLpVec3 velocity
        putAngle pitch
        putAngle yaw
        putAngle headYaw
        maybe (put (VarInt 0)) put entityData

newtype PlayerInfoUpdate = AddPlayers [GameProfile]

putLengthedList :: (a -> Put) -> [a] -> Put
putLengthedList putItem items = do
    put (VarInt (unsafeInto @Int32 (length items)))
    traverse_ putItem items

instance Send PlayerInfoUpdate where
    type SendState PlayerInfoUpdate = Play

    putPacket (AddPlayers profiles) = do
        put (VarInt 0x47)
        putWord8 0x1 -- TODO REVISIT
        putLengthedList (\profile -> put profile.uuid *> put profile.username *> putProperties profile) profiles

newtype RemoveEntities
    = RemoveEntities
        [EntityId]

instance Send RemoveEntities where
    type SendState RemoveEntities = Play

    putPacket (RemoveEntities entities) = do
        put (VarInt 0x4E)
        putLengthedList (\(EntityId id') -> put (VarInt id')) entities

newtype PlayerInfoRemove = PlayerInfoRemove [UUID]

instance Send PlayerInfoRemove where
    type SendState PlayerInfoRemove = Play

    putPacket (PlayerInfoRemove uuids) = do
        put (VarInt 0x46)
        putLengthedList put uuids

data TeleportEntity = TeleportEntity
    { entityId :: EntityId
    , positionPath :: PositionPath
    , yaw :: Float
    , pitch :: Float
    , onGround :: Bool
    }

data PositionPath = Linear {x :: Double, y :: Double, z :: Double} | Stepped {steps :: [Void]}

instance Send TeleportEntity where
    type SendState TeleportEntity = Play

    putPacket (TeleportEntity{..}) = do
        put (VarInt 0x23)
        putEntityIdAsVarInt entityId
        case positionPath of
            Linear{..} -> do
                put (VarInt 0)
                putDoublebe x
                putDoublebe y
                putDoublebe z
            Stepped{..} -> error "todo"

        putFloatbe yaw
        putFloatbe pitch
        put onGround

data SetHeadRotation = SetHeadRotation
    { entityId :: EntityId
    , headYaw :: Angle
    }

instance Send SetHeadRotation where
    type SendState SetHeadRotation = Play

    putPacket (SetHeadRotation{..}) = do
        put (VarInt 0x55)
        putEntityIdAsVarInt entityId
        putAngle headYaw

data SetEntityMetadata = SetEntityMetadata
    { entity :: EntityId
    , metadata :: EntityMetadata
    }

newtype EntityMetadata = EntityMetadata [MetaEntry]

instance Send SetEntityMetadata where
    type SendState SetEntityMetadata = Play

    putPacket (SetEntityMetadata{metadata = EntityMetadata entries, ..}) = do
        put (VarInt 0x65)
        putEntityIdAsVarInt entity

        for_ entries putMetaEntry

        putWord8 0xff -- end of array

data MetaKey e a where
    SharedFlags :: MetaKey e [EntityFlag]
    PoseKey :: MetaKey e Pose

keyIndex :: MetaKey e a -> Word8
keyIndex SharedFlags = 0
keyIndex PoseKey = 6

data MetaEntry where
    (:=) :: MetaKey e a -> a -> MetaEntry

putMetaEntry :: MetaEntry -> Put
putMetaEntry (key := value) = do
    putWord8 (keyIndex key)
    putMetaValue (toMetaValue key value)

data EntityFlag
    = OnFire
    | PressingSneakKey
    | Sprinting
    | SwimmingFlag
    | Invisible
    | Glowing
    | ElytraFlying
    deriving (Bounded, Enum)

instance BitMask EntityFlag where
    maskId = \case
        OnFire -> 0x01
        PressingSneakKey -> 0x02
        Sprinting -> 0x08 -- note: 0x04 is unused (previously riding)
        SwimmingFlag -> 0x10
        Invisible -> 0x20
        Glowing -> 0x40
        ElytraFlying -> 0x80

toMetaValue :: MetaKey e a -> a -> MetaValue
toMetaValue SharedFlags flags = MByte (toBitMask flags)
toMetaValue PoseKey pose = MPose pose

data MetaValue
    = MByte Word8
    | MVarInt VarInt
    | MFloat Float
    | MBoolean Bool
    | MPose Pose

metaTag :: MetaValue -> VarInt
metaTag (MByte _) = VarInt 0
metaTag (MVarInt _) = VarInt 1
metaTag (MFloat _) = VarInt 3
metaTag (MBoolean _) = VarInt 8
metaTag (MPose _) = VarInt 20

putMetaValue :: MetaValue -> Put
putMetaValue val = do
    put (metaTag val)
    case val of
        MByte b -> putWord8 b
        MVarInt v -> put v
        MFloat f -> putFloatbe f
        MBoolean b -> put b
        MPose p -> putPose p

data Pose
    = Standing
    | FallFlying
    | Sleeping
    | Swimming
    | SpinAttack
    | Sneaking
    | LongJumping
    | Dying
    | Croaking
    | UsingTongue
    | Sitting
    | Roaring
    | Sniffing
    | Emerging
    | Digging
    | Sliding
    | Shooting
    | Inhaling

putPose :: Pose -> Put
putPose = put . VarInt . poseVal

poseVal :: Pose -> Int32
poseVal Standing = 0
poseVal FallFlying = 1
poseVal Sleeping = 2
poseVal Swimming = 3
poseVal SpinAttack = 4
poseVal Sneaking = 5
poseVal LongJumping = 6
poseVal Dying = 7
poseVal Croaking = 8
poseVal UsingTongue = 9
poseVal Sitting = 10
poseVal Roaring = 11
poseVal Sniffing = 12
poseVal Emerging = 13
poseVal Digging = 14
poseVal Sliding = 15
poseVal Shooting = 16
poseVal Inhaling = 17

instance Receive Play where
    data Incoming Play
        = AcceptTeleportation
            { teleportId :: VarInt
            , x :: Double
            , y :: Double
            , z :: Double
            , yaw :: Float
            , pitch :: Float
            }
        | ClientTickEnd
        | PlayPluginMessageSB PluginMessage
        | PlayerLoaded
        | SetPlayerPosition {x :: Double, feetY :: Double, z :: Double, flags :: [SetMovementFlag]}
        | SetPlayerRotation {yaw :: Float, pitch :: Float, rotationFlags :: [SetMovementFlag]}
        | SetPlayerPositionAndRotation {x :: Double, feetY :: Double, z :: Double, yaw :: Float, pitch :: Float, rotationFlags :: [SetMovementFlag]}
        | SetPlayerMovementFlags [SetMovementFlag]
        | KeepAliveSB {keepAliveId :: Int64}
        | PlayerInput [PlayerInputType]
        | ChatMessage Text
        | UnknownPacketPlay VarInt ByteString
        deriving (Show)

    getIncoming (VarInt 0x0) = do
        teleportId <- get @VarInt
        x <- getDoublebe
        y <- getDoublebe
        z <- getDoublebe
        yaw <- getFloatbe
        pitch <- getFloatbe
        pure $ AcceptTeleportation{..}
    getIncoming (VarInt 0xD) = pure ClientTickEnd
    getIncoming (VarInt 0x2C) = pure PlayerLoaded
    getIncoming (VarInt 0x1E) = SetPlayerPosition <$> getDoublebe <*> getDoublebe <*> getDoublebe <*> fmap fromBitMask getWord8
    getIncoming (VarInt 0x2B) = PlayerInput <$> fmap fromBitMask getWord8
    getIncoming (VarInt 0x16) = PlayPluginMessageSB <$> getPluginMessage
    getIncoming (VarInt 0x20) = SetPlayerRotation <$> getFloatbe <*> getFloatbe <*> fmap fromBitMask getWord8
    getIncoming (VarInt 0x1F) = SetPlayerPositionAndRotation <$> getDoublebe <*> getDoublebe <*> getDoublebe <*> getFloatbe <*> getFloatbe <*> fmap fromBitMask getWord8
    getIncoming (VarInt 0x21) = SetPlayerMovementFlags <$> fmap fromBitMask getWord8
    getIncoming (VarInt 0x1C) = KeepAliveSB <$> getInt64be
    getIncoming (VarInt 0x9) = do
        contents <- getString 256
        _rest <- getRemainingLazyByteString -- dont care about this yet
        pure (ChatMessage contents)
    getIncoming packetId = UnknownPacketPlay packetId . toStrict <$> getRemainingLazyByteString

-- | Read a length-prefixed packet, verifying the remaining data is of the given length
getFrame ::
    -- | Given a packet id, parse the packet body
    (VarInt -> Get a) ->
    Get a
getFrame body = do
    len <- getVarInt
    when (len < 1 || len > 0x1fffff) $ fail "bad frame length"
    isolate len (get @VarInt >>= body)
