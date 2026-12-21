{-# LANGUAGE RecordWildCards #-}

module Packet.Play.Movement (
    SyncPlayerPosition (..),
    TeleportFlag (..),
    TeleportEntity (..),
    PositionPath (..),
    SetHeadRotation (..),
    SwingAnimation (..),
    Hand (..),
    SwingAnimationType (..),
) where

import Data.Binary
import Data.Binary.Put (putDoublebe, putFloatbe)
import Packet.Class
import Packet.Play (Play)
import Packet.Types
import Prelude hiding (get, put)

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

data SwingAnimation = SwingAnimation
    { entityId :: EntityId
    , hand :: Hand
    , animationType :: SwingAnimationType
    , duration :: VarInt
    }

data Hand = MainHand | OffHand

handVal :: Hand -> VarInt
handVal MainHand = VarInt 0
handVal OffHand = VarInt 1

data SwingAnimationType = None | Whack | Stab

animationTypeVal :: SwingAnimationType -> VarInt
animationTypeVal None = VarInt 0
animationTypeVal Whack = VarInt 1
animationTypeVal Stab = VarInt 2

instance Send SwingAnimation where
    type SendState SwingAnimation = Play

    putPacket SwingAnimation{..} = do
        put (VarInt 0x7B)
        putEntityIdAsVarInt entityId
        put (handVal hand)
        put (animationTypeVal animationType)
        put duration
