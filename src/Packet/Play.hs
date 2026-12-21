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
) where

import Data.Binary
import Data.Binary.Get (getDoublebe, getFloatbe, getInt64be, getRemainingLazyByteString)
import Packet.Class
import Packet.Types
import Packet.Types.Entity (getEntityIdAsVarInt)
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

data SetMovementFlag = OnGround | PushingAgainstWall deriving (Show, Enum, Bounded, Eq)

instance BitMask SetMovementFlag where
    maskId OnGround = 0x01
    maskId PushingAgainstWall = 0x2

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
    getIncoming (VarInt 0x9) = do
        contents <- getString 256
        _rest <- getRemainingLazyByteString -- dont care about this yet
        pure (ChatMessage contents)
    getIncoming packetId = UnknownPacketPlay packetId . toStrict <$> getRemainingLazyByteString
