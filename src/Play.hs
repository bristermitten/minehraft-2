{-# LANGUAGE RecordWildCards #-}

module Play where

import Connection
import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM (swapTVar)
import Control.Concurrent.STM.TBMQueue
import Control.Exception (bracket)
import Control.Monad.Error.Class
import Data.Bits (Bits (..))
import Data.Map.Strict qualified as Map
import Packet (ConnState (Play), DisconnectPlayer (..), GameEvent (..), GameMode (..), Incoming (..), KeepAlive (..), Send (SendState), SendLogin (..), SetCenterChunk (..), SyncPlayerPosition (..), SystemChat (..), UnloadChunk (..))
import Packet.Chunk (chunkData)
import Packet.Types (GameProfile (..), VarInt (VarInt), boundedTextVal, counted, mkIdentifier)
import Player
import Server
import World

register :: GameProfile -> TVar (Map PlayerId Player) -> TBMQueue ByteString -> STM Player
register gameProfile playerMap outbox = do
    currentPlayers <- readTVar playerMap
    let newPlayerId = maybe (PlayerId 0) (next . fst) (Map.lookupMax currentPlayers)
          where
            next (PlayerId n) = PlayerId (n + 1)
    let player = Player newPlayerId outbox gameProfile
    modifyTVar' playerMap (Map.insert newPlayerId player)
    pure player

unregister :: TVar (Map PlayerId Player) -> Player -> STM ()
unregister players player =
    modifyTVar' players (Map.delete player.playerId)

servePlay :: (MonadIO m, MonadError Text m) => ServerState -> TBMQueue ByteString -> GameProfile -> Connection Play -> m ()
servePlay serverState outbox profile conn = do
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
        packet <- maybe (throwError "chunk too large") pure (chunkData pos (chunkWithFloor serverState.plainsBiome))
        send conn packet

    pending <- newTVarIO Nothing
    let initialPlayState = PlayState (Just (VarInt 67)) (ChunkPos 0 0)

    result <-
        liftIO
            $ bracket
                ( atomically
                    ( register profile serverState.players outbox
                        <* broadcastPacket
                            serverState.players
                            (SystemChat (decodeUtf8 $ boundedTextVal profile.username <> " joined the game!! wow how awesome") False)
                    )
                )
                ( \player ->
                    atomically
                        ( unregister serverState.players player
                            <* broadcastPacket
                                serverState.players
                                (SystemChat (decodeUtf8 $ boundedTextVal profile.username <> " left the MineHraft server :(") False)
                        )
                )
            $ \player -> do
                putStrLn $ "Entering playLoop for " <> show (player.playerId, player.gameProfile)
                let playEnv = PlayEnv conn pending serverState player
                race
                    (runExceptT (runReaderT (ticker 0) playEnv))
                    (runExceptT (runReaderT (evalStateT playLoop initialPlayState) playEnv))
    either throwError pure (either (fmap absurd) id result)

-- | Send a keep-alive every 10 seconds, giving up if the last one went unanswered
ticker ::
    (MonadIO m, MonadError Text m, MonadReader PlayEnv m) =>
    -- | the ID to use
    Int64 ->
    m Void
ticker keepAliveId = do
    pending <- asks (.pendingKeepAlive)
    previousId <- atomically (swapTVar pending (Just keepAliveId)) -- mark that we're sending the new one, and retrieve the old one
    -- if the old one is present then we've reached a new ticker iteration without the client replying, so they presumably timed out
    when (isJust previousId) $ throwError "keep-alive timed out"
    sendPacket (KeepAlive keepAliveId)
    liftIO (threadDelay 10_000_000)
    ticker (keepAliveId + 1)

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

-- | Current state about a player
data PlayState = PlayState
    { pendingTeleport :: Maybe VarInt
    , currentChunk :: ChunkPos
    }

-- | Current unmodifiable environment that the player has access too
data PlayEnv = PlayEnv
    { connection :: Connection Play
    , pendingKeepAlive :: TVar (Maybe Int64)
    , serverState :: ServerState
    , player :: Player
    }

kickClient :: (MonadIO m, MonadError Text m, MonadReader PlayEnv m) => Text -> m ()
kickClient message = do
    conn <- asks (.connection)
    send conn (DisconnectPlayer message)

recvPacket :: (MonadReader PlayEnv m, MonadIO m, MonadError Text m) => m (Incoming Play)
recvPacket = asks (.connection) >>= recv

sendPacket :: (MonadReader PlayEnv m, Send p, SendState p ~ Play, MonadIO m, MonadError Text m) => p -> m ()
sendPacket packet =
    asks (.connection)
        >>= (`send` packet)

playLoop :: (MonadIO m, MonadError Text m, MonadReader PlayEnv m, MonadState PlayState m) => m ()
playLoop =
    recvPacket >>= \case
        KeepAliveSB{keepAliveId} -> do
            playEnv <- ask
            matched <- atomically (ackKeepAlive playEnv.pendingKeepAlive keepAliveId)
            unless matched $ throwError ("unexpected keep-alive id: " <> show keepAliveId)
            playLoop
        AcceptTeleportation{..} -> do
            playState <- get
            case playState.pendingTeleport of
                Just expected ->
                    if teleportId == expected
                        then do
                            put playState{pendingTeleport = Nothing}
                            playLoop
                        else kickClient "AcceptTeleportation state mismatch"
                Nothing -> kickClient "Unexpected AcceptTeleportation"
        SetPlayerPosition{..} -> updatePlayerPosition x z
        SetPlayerPositionAndRotation{..} -> updatePlayerPosition x z
        ClientTickEnd -> playLoop -- useless to print it
        ChatMessage message -> do
            serverState <- asks (.serverState)
            author <- (.username) . (.gameProfile) <$> asks (.player)
            broadcastRes <-
                atomically $
                    broadcastPacket
                        serverState.players
                        (SystemChat ("[" <> decodeUtf8 (boundedTextVal author) <> "] " <> message) False)
            case broadcastRes of
                Right _ok -> playLoop
                Left bad ->
                    putStrLn ("Failed to encode chat broadcast: " <> show bad) *> playLoop
        packet -> print packet *> playLoop
  where
    updatePlayerPosition x z = do
        let chunkX = floor @_ @Int32 x `shiftR` 4
        let chunkZ = floor @_ @Int32 z `shiftR` 4

        playState <- get
        playEnv <- ask
        let newState = playState{currentChunk = ChunkPos chunkX chunkZ}

        when (newState.currentChunk /= playState.currentChunk) $ do
            sendPacket (SetCenterChunk newState.currentChunk)
            let (chunksToLoad, chunksToUnload) = chunkChanges 5 playState.currentChunk newState.currentChunk

            for_ chunksToUnload $ \unload ->
                sendPacket (UnloadChunk unload)

            for_ chunksToLoad $ \load ->
                whenJust (chunkData load (chunkWithFloor playEnv.serverState.plainsBiome)) $ \chunk ->
                    sendPacket chunk

        playLoop


broadcastPacket :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> p -> STM (Either Text ())
broadcastPacket playerMap contents = do
    players <- readTVar playerMap
    case encodePacket contents of
        Right encoded -> do
            for_ players $ \player ->
                tryWriteTBMQueue player.packetSink encoded
            pure (Right ())
        Left e -> pure (Left e)