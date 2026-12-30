{-# LANGUAGE RecordWildCards #-}

module Packet.Play (
    Play,
    Incoming (..),
    GameMode (..),
    gameModeId,
    putGameMode,
    DeathLocation (..),
    PlayerInputType (..),
    SetMovementFlag (..),
    PlayerActionStatus(..),
    blockFaceOffsetPosition,
) where

import Data.Binary
import Data.Binary.Get (getDoublebe, getFloatbe, getInt16be, getInt64be, getRemainingLazyByteString, getWord16be)
import Item
import Packet.Class
import Packet.Types
import Packet.Types.Entity (Hand, getEntityIdAsVarInt, getHand)
import Prelude hiding (get, put)

-- | Type marker for the play phase
data Play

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

data SetMovementFlag = OnGround | PushingAgainstWall
    deriving
        (Show, Enum, Bounded, Eq)

instance BitMask SetMovementFlag where
    maskId OnGround = 0x01
    maskId PushingAgainstWall = 0x2

data PlayerCommandAction
    = StopSleeping
    | StartSprinting
    | StopSprinting
    | StartRidingJump
    | StopRidingJump
    | OpenInventory
    | StartFallFlying
    deriving (Show)

getAction :: Get PlayerCommandAction
getAction =
    get @VarInt >>= \case
        VarInt 0 -> pure StopSleeping
        VarInt 1 -> pure StartSprinting
        VarInt 2 -> pure StopSprinting
        VarInt 3 -> pure StartRidingJump
        VarInt 4 -> pure StopRidingJump
        VarInt 5 -> pure OpenInventory
        VarInt 6 -> pure StartFallFlying
        other -> fail $ "Unknown PlayerCommandAction " <> show other

data BlockFace
    = Bottom
    | Top
    | North
    | South
    | West
    | East
    deriving stock (Show)

blockFaceOffsetPosition :: BlockFace -> Position -> Position
blockFaceOffsetPosition Bottom pos = pos{Packet.Types.y = pos.y - 1}
blockFaceOffsetPosition Top pos = pos{Packet.Types.y = pos.y + 1}
blockFaceOffsetPosition North pos = pos{Packet.Types.z = pos.z - 1}
blockFaceOffsetPosition South pos = pos{Packet.Types.z = pos.z + 1}
blockFaceOffsetPosition West pos = pos{Packet.Types.x = pos.x - 1}
blockFaceOffsetPosition East pos = pos{Packet.Types.x = pos.x + 1}

getBlockFace :: Get BlockFace
getBlockFace =
    get @VarInt >>= \case
        VarInt 0 -> pure Bottom
        VarInt 1 -> pure Top
        VarInt 2 -> pure North
        VarInt 3 -> pure South
        VarInt 4 -> pure West
        VarInt 5 -> pure East
        other -> fail $ "Unknown BlockFace " <> show other

data PlayerActionStatus
    = StartDigging
    | CancelDigging
    | FinishDigging
    | DropItemStack
    | DropSingleItem
    | ReleaseUseItem
    | SwapItemWithOffhand
    | Stab
    deriving stock (Eq, Show)

getPlayerActionStatus :: Get PlayerActionStatus
getPlayerActionStatus =
    get @VarInt >>= \case
        VarInt 0 -> pure StartDigging
        VarInt 1 -> pure CancelDigging
        VarInt 2 -> pure FinishDigging
        VarInt 3 -> pure DropItemStack
        VarInt 4 -> pure DropSingleItem
        VarInt 5 -> pure ReleaseUseItem
        VarInt 6 -> pure SwapItemWithOffhand
        VarInt 7 -> pure Stab
        other -> fail $ "Unknown PlayerActionStatus " <> show other

-- Player Action sends BlockFace as a byte8 rather than VarInt
getBlockFaceAsByte :: Get BlockFace
getBlockFaceAsByte =
    getWord8 >>= \case
        0 -> pure Bottom
        1 -> pure Top
        2 -> pure North
        3 -> pure South
        4 -> pure West
        5 -> pure East
        other -> fail $ "Unknown BlockFace byte " <> show other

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
        | Punch
        | Attack EntityId
        | PlayerCommand {id :: EntityId, action :: PlayerCommandAction, actionData :: VarInt}
        | ContainerClose VarInt
        | SetCreativeModeSlot Int16 (Maybe ItemStack)
        | SetCarriedItem Word16
        | UseItemOn
            { hand :: Hand
            , location :: Position
            , face :: BlockFace
            , cursorX :: Float
            , cursorY :: Float
            , cursorZ :: Float
            , insideBlock :: Bool
            , worldBorderHit :: Bool
            , sequence :: VarInt
            }
        | UseItem {hand :: Hand, sequence :: VarInt, yaw :: Float, pitch :: Float}
        | PlayerAction
            { actionStatus :: PlayerActionStatus
            , location :: Position
            , face :: BlockFace
            , actionSequence :: VarInt
            }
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
    getIncoming (VarInt 0x2E) = pure Punch
    getIncoming (VarInt 0x1E) = SetPlayerPosition <$> getDoublebe <*> getDoublebe <*> getDoublebe <*> fmap fromBitMask getWord8
    getIncoming (VarInt 0x2B) = PlayerInput <$> fmap fromBitMask getWord8
    getIncoming (VarInt 0x16) = PlayPluginMessageSB <$> getPluginMessage
    getIncoming (VarInt 0x20) = SetPlayerRotation <$> getFloatbe <*> getFloatbe <*> fmap fromBitMask getWord8
    getIncoming (VarInt 0x1F) = SetPlayerPositionAndRotation <$> getDoublebe <*> getDoublebe <*> getDoublebe <*> getFloatbe <*> getFloatbe <*> fmap fromBitMask getWord8
    getIncoming (VarInt 0x21) = SetPlayerMovementFlags <$> fmap fromBitMask getWord8
    getIncoming (VarInt 0x1C) = KeepAliveSB <$> getInt64be
    getIncoming (VarInt 0x1) = Attack <$> getEntityIdAsVarInt
    getIncoming (VarInt 0x2A) = PlayerCommand <$> getEntityIdAsVarInt <*> getAction <*> get @VarInt
    getIncoming (VarInt 0x13) = ContainerClose <$> get @VarInt
    getIncoming (VarInt 57) = SetCreativeModeSlot <$> getInt16be <*> getSlot
    getIncoming (VarInt 54) = SetCarriedItem <$> getWord16be
    getIncoming (VarInt 66) =
        UseItemOn
            <$> getHand
            <*> get @Position
            <*> getBlockFace
            <*> getFloatbe
            <*> getFloatbe
            <*> getFloatbe
            <*> get @Bool
            <*> get @Bool
            <*> get @VarInt
    getIncoming (VarInt 0x43) =
        UseItem <$> getHand <*> get @VarInt <*> getFloatbe <*> getFloatbe
    getIncoming (VarInt 0x9) = do
        contents <- getString 256
        _rest <- getRemainingLazyByteString -- dont care about this yet
        pure (ChatMessage contents)
    getIncoming (VarInt 0x29) =
        PlayerAction
            <$> getPlayerActionStatus
            <*> get @Position
            <*> getBlockFaceAsByte
            <*> get @VarInt
    getIncoming packetId = UnknownPacketPlay packetId . toStrict <$> getRemainingLazyByteString
