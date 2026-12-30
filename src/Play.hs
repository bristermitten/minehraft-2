module Play (
    servePlay,
) where

import Colog
import Connection
import Control.Concurrent.Async
import Control.Concurrent.STM.TBMQueue
import Control.Exception (bracket)
import Control.Monad.Error.Class
import Logging (logIO, withPrefix)
import Packet (GameEvent (..), GameMode (..), Play, SendLogin (..), SetCenterChunk (..), SyncPlayerPosition (..))
import Packet.Chunk (chunkData)
import Packet.Types
import Play.Env
import Play.Handler
import Play.Join
import Play.KeepAlive
import Player
import Server
import World

servePlay :: (MonadIO m, MonadError Text m) => ServerState -> TBMQueue ByteString -> GameProfile -> Connection Play -> m ()
servePlay serverState outbox profile conn = do
    dimensionName <- maybe (throwError "Malformed dimension id") pure (mkIdentifier "minecraft:overworld")
    dimensions <- maybe (throwError "Malformed dimensions") pure (counted [dimensionName])

    entityId <- atomically (freshEntity serverState)

    let playerLogger = withPrefix (gameProfileName profile) serverState.logger

    let loginPacket =
            SendLogin
                { entityId = entityId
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
                , gameMode = Creative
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

    send conn StartWaitingForChunks

    send conn (SetCenterChunk (ChunkPos 0 0))

    for_ (chunksAround 5 (ChunkPos 0 0)) $ \pos -> do
        chunk <- atomically (getChunk serverState.world pos)
        packet <-
            maybe
                (throwError "chunk too large")
                pure
                (chunkData pos chunk)
        send conn packet

    pending <- newTVarIO Nothing
    let initialPlayState = PlayState (Just (VarInt 67)) (ChunkPos 0 0)

    result <-
        liftIO
            $ bracket
                (atomically (onJoin profile serverState entityId outbox))
                (atomically . onLeave serverState)
            $ \player -> do
                logIO playerLogger Info "Entering playLoop"
                let playEnv = PlayEnv conn pending serverState player playerLogger
                race
                    (runExceptT (runReaderT (ticker 0) playEnv))
                    (runExceptT (runReaderT (evalStateT playLoop initialPlayState) playEnv))
    either throwError pure (either (fmap absurd) (fmap absurd) result)

playLoop :: (MonadIO m, MonadError Text m, MonadReader PlayEnv m, MonadState PlayState m) => m Void
playLoop =
    infinitely
        (recvPacket >>= handlePacket)
