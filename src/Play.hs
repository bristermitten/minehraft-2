{-# LANGUAGE RecordWildCards #-}

module Play where

import Connection
import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM (swapTVar)
import Control.Monad.Error.Class
import Data.Bits (Bits (..))
import Packet (ConnState (Play), DisconnectPlayer (..), GameEvent (..), GameMode (..), Incoming (..), KeepAlive (..), SendLogin (..), SetCenterChunk (..), SyncPlayerPosition (..), UnloadChunk (..))
import Packet.Chunk (chunkData)
import Packet.Types (VarInt (VarInt), counted, mcString, mkIdentifier)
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
        packet <- maybe (throwError "chunk too large") pure (chunkData pos (chunkWithFloor biome))
        send conn packet

    pending <- newTVarIO Nothing
    let initialPlayState = PlayState (Just (VarInt 67)) (ChunkPos 0 0)
    result <-
        liftIO $
            race
                (runExceptT (ticker conn pending 0))
                (runExceptT (playLoop conn pending initialPlayState biome))
    either throwError pure (either (fmap absurd) id result)

-- | Send a keep-alive every 10 seconds, giving up if the last one went unanswered
ticker ::
    (MonadIO m, MonadError Text m) =>
    Connection Play ->
    -- | the previously sent keepalive id if present.
    TVar (Maybe Int64) ->
    -- | the ID to use
    Int64 ->
    m Void
ticker conn pending keepAliveId = do
    previousId <- atomically (swapTVar pending (Just keepAliveId)) -- mark that we're sending the new one, and retrieve the old one
    -- if the old one is present then we've reached a new ticker iteration without the client replying, so they presumably timed out
    when (isJust previousId) $ throwError "keep-alive timed out"
    send conn (KeepAlive keepAliveId)
    liftIO (threadDelay 10_000_000)
    ticker conn pending (keepAliveId + 1)

{- | Handle the client's reply to a keep alive.
Returns 'True' if the reply was well formed, or 'False' if there was a mismatch
-}
ackKeepAlive ::
    -- | The most recently sent keepalive id
    TVar (Maybe Int64) ->
    -- | the reply the client sent
    Int64 ->
    STM Bool
ackKeepAlive pending reply = do
    expected <- readTVar pending
    if expected == Just reply
        then do
            writeTVar pending Nothing
            pure True
        else pure False

data PlayState = PlayState
    { pendingTeleport :: Maybe VarInt
    , currentChunk :: ChunkPos
    }

kickClient :: (MonadIO m, MonadError Text m) => Connection Play -> Text -> m ()
kickClient conn message = do
    send conn (DisconnectPlayer message)

playLoop :: (MonadIO m, MonadError Text m) => Connection Play -> TVar (Maybe Int64) -> PlayState -> BiomeId -> m ()
playLoop conn pending playState biome =
    recv conn >>= \case
        KeepAliveSB{keepAliveId} -> do
            matched <- atomically (ackKeepAlive pending keepAliveId)
            unless matched $ throwError ("unexpected keep-alive id: " <> show keepAliveId)
            playLoop conn pending playState biome
        AcceptTeleportation{..} ->
            case playState.pendingTeleport of
                Just expected ->
                    if teleportId == expected
                        then playLoop conn pending playState{pendingTeleport = Nothing} biome
                        else kickClient conn "AcceptTeleportation state mismatch"
                Nothing -> kickClient conn "Unexpected AcceptTeleportation"
        SetPlayerPosition{..} -> updatePlayerPosition x z
        SetPlayerPositionAndRotation{..} -> updatePlayerPosition x z
        packet -> print packet *> playLoop conn pending playState biome
  where
    updatePlayerPosition x z = do
        let chunkX = floor @_ @Int32 x `shiftR` 4
        let chunkZ = floor @_ @Int32 z `shiftR` 4

        let newState = playState{currentChunk = ChunkPos chunkX chunkZ}

        let (chunksToLoad, chunksToUnload) = chunkChanges 5 playState.currentChunk newState.currentChunk

        when (newState.currentChunk /= playState.currentChunk) $
            send conn (SetCenterChunk newState.currentChunk)

        for_ chunksToUnload $ \unload ->
            send conn (UnloadChunk unload)

        for_ chunksToLoad $ \load ->
            whenJust (chunkData load (chunkWithFloor biome)) $ \chunk ->
                send conn chunk

        playLoop conn pending newState biome