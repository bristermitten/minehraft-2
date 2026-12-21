{-# LANGUAGE RecordWildCards #-}

module Packet.Play.Session (
    SendLogin (..),
    KeepAlive (..),
    DisconnectPlayer (..),
    GameEvent (..),
) where

import Data.Binary
import Data.Binary.Put (putByteString, putFloatbe, putInt64be, putWord16be)
import Data.ByteString qualified as BS
import Data.Text qualified as Text
import Packet.Class
import Packet.Play (DeathLocation (..), GameMode (..), Play, gameModeId, putGameMode)
import Packet.Types
import Witch
import Prelude hiding (get, put)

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

newtype KeepAlive = KeepAlive Int64

instance Send KeepAlive where
    type SendState KeepAlive = Play
    putPacket (KeepAlive value) = put (VarInt 0x2D) *> putInt64be value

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
