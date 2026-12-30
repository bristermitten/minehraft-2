module Play (
    servePlay,
) where

import Colog
import Connection
import Control.Concurrent.Async
import Control.Concurrent.STM.TBMQueue
import Control.Exception (bracket)
import Control.Monad.Error.Class
import Data.Bits
import Logging (logIO, withPrefix)
import Packet
import Packet (GameEvent (..), GameMode (..), Play, SendLogin (..), SetCenterChunk (..), SyncPlayerPosition (..))
import Packet.Chunk (chunkData)
import Packet.Types
import Play.Env
import Play.Handler
import Play.Join
import Play.KeepAlive
import Player
import Player (register)
import Player.State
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

    pendingKeepAlive <- newTVarIO Nothing
    result <-
        liftIO
            $ bracket
                (atomically (register profile serverState.players entityId outbox))
                (atomically . onLeave serverState)
            $ \player -> runExceptT $ do
                pState <- readTVarIO player.state
                let pos = pState.position
                    startChunk = ChunkPos (floor @_ @Int32 pos.x `shiftR` 4) (floor @_ @Int32 pos.z `shiftR` 4)
                    teleportId = VarInt 64
                send
                    conn
                    SyncPlayerPosition
                        { teleportId = teleportId
                        , x = pos.x
                        , y = pos.y
                        , z = pos.z
                        , velX = 0
                        , velY = 0
                        , velZ = 0
                        , yaw = pos.yaw
                        , pitch = pos.pitch
                        , flags = []
                        }
                send conn StartWaitingForChunks
                send conn (SetCenterChunk startChunk)

                for_ (chunksAround 5 startChunk) $ \cPos -> do
                    chunk <- atomically (getChunk serverState.world cPos)
                    packet <- maybe (throwError "chunk too large") pure (chunkData cPos chunk)
                    send conn packet

                atomically (announceJoin serverState player)
                logIO playerLogger Info "Entering playLoop"

                let initialPlayState = PlayState (Just teleportId) startChunk
                    playEnv = PlayEnv conn pendingKeepAlive serverState player playerLogger
                playLoopResult <-
                    liftIO $
                        race
                            (runExceptT (runReaderT (ticker 0) playEnv))
                            (runExceptT (runReaderT (evalStateT playLoop initialPlayState) playEnv))
                either (either throwError absurd) (either throwError absurd) playLoopResult
    either throwError pure result

playLoop :: (MonadIO m, MonadError Text m, MonadReader PlayEnv m, MonadState PlayState m) => m Void
playLoop =
    infinitely
        (recvPacket >>= handlePacket)
