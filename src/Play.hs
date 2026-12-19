{-# LANGUAGE RecordWildCards #-}

module Play where

import Connection
import Control.Monad.Error.Class
import Packet (ConnState (Play), GameEvent (..), GameMode (..), Incoming (..), KeepAlive (..), SendLogin (..), SetCenterChunk (..), SyncPlayerPosition (..))
import Packet.Chunk (chunkData)
import Packet.Types (VarInt (VarInt), counted, mkIdentifier)
import World

servePlay :: (MonadIO m, MonadError Text m) => BiomeId -> Connection Play -> m ()
servePlay biome conn = do
    dimensionName <- maybe (throwError "Malformed dimension id") pure (mkIdentifier "minecraft:overworld")
    dimensions <- maybe (throwError "Malformed dimensions") pure (counted [dimensionName])
    let loginPacket =
            SendLogin
                { entityId = 1
                , hardcore = False
                , dimensionNames = dimensions
                , maxPlayers = VarInt 20
                , viewDistance = VarInt 12
                , simulationDistance = VarInt 12
                , reducedDebugInfo = False
                , enableRespawnScreen = True
                , doLimitedCrafting = False
                , dimensionType = VarInt 0 -- todo check
                , dimensionName = dimensionName
                , hashedSeed = 0 -- todo
                , gameMode = Spectator
                , previousGameMode = Nothing
                , isDebug = False
                , isFlat = False
                , deathLocation = Nothing
                , portalCooldown = VarInt 0
                , seaLevel = VarInt 64
                , onlineMode = False
                , enforcesSecureChat = False
                }
    send conn loginPacket
    let tpPacket =
            SyncPlayerPosition
                { teleportId = VarInt 67
                , x = 0
                , y = 64
                , z = 0
                , velX = 0
                , velY = 0
                , velZ = 0
                , yaw = 0
                , pitch = 0
                , flags = []
                }
    send conn tpPacket

    verifyAcceptTP conn (VarInt 67)

    send conn StartWaitingForChunks

    send conn (SetCenterChunk (VarInt 0) (VarInt 0))

    for_ [ChunkPos x z | x <- [-2 .. 2], z <- [-2 .. 2]] $ \pos -> do
        packet <- maybe (throwError "chunk too large") pure (chunkData pos (chunkWithFloor biome))
        send conn packet

    playLoop conn 0

verifyAcceptTP :: (MonadError Text m, MonadIO m) => Connection Play -> VarInt -> m ()
verifyAcceptTP conn expectedTPID =
    recv conn >>= \case
        AcceptTeleportation{..} -> if teleportId == expectedTPID then pure () else throwError ("Bad teleportId from AcceptTeleportation: " <> show teleportId)
        other -> print other *> verifyAcceptTP conn expectedTPID

playLoop :: (MonadIO m, MonadError Text m) => Connection Play -> Int -> m ()
playLoop conn ticks =
    recv conn >>= \case
        ClientTickEnd
            | ticks >= 200 -> send conn (KeepAlive 0) *> playLoop conn 0
            | otherwise -> playLoop conn (ticks + 1)
        packet -> print packet *> playLoop conn ticks
