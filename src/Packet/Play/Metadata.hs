module Packet.Play.Metadata (
    EntityMetadata (..),
    MetaKey (..),
    MetaEntry (..),
    putMetaEntry,
    EntityFlag (..),
    Pose (..),
) where

import Data.Binary
import Data.Binary.Put (putFloatbe)
import Packet.Types
import Prelude hiding (get, put)

newtype EntityMetadata = EntityMetadata [MetaEntry]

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
    deriving (Bounded, Enum, Eq)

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
    deriving (Eq)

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
