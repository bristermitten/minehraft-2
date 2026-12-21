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
import Packet (
    ConnState (Play),
    DisconnectPlayer (..),
    EntityFlag (..),
    EntityMetadata (..),
    GameEvent (..),
    GameMode (..),
    Incoming (..),
    KeepAlive (..),
    MetaEntry (..),
    MetaKey (..),
    PlayerInfoRemove (PlayerInfoRemove),
    PlayerInfoUpdate (..),
    PlayerInputType (InputSneak),
    Pose (..),
    PositionPath (..),
    RemoveEntities (RemoveEntities),
    Send (SendState),
    SendLogin (..),
    SetCenterChunk (..),
    SetEntityMetadata (..),
    SetHeadRotation (SetHeadRotation),
    SetMovementFlag (OnGround),
    SpawnEntity (..),
    SyncPlayerPosition (..),
    SystemChat (..),
    TeleportEntity (..),
    UnloadChunk (..),
 )
import Packet.Chunk (chunkData)
import Packet.Types
import Player
import Server
import World

servePlay :: (MonadIO m, MonadError Text m) => ServerState -> TBMQueue ByteString -> GameProfile -> Connection Play -> m ()
servePlay serverState outbox profile conn = do
    dimensionName <- maybe (throwError "Malformed dimension id") pure (mkIdentifier "minecraft:overworld")
    dimensions <- maybe (throwError "Malformed dimensions") pure (counted [dimensionName])

    entityId <- atomically (freshEntity serverState)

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
        packet <- maybe (throwError "chunk too large") pure (chunkData pos (chunkWithFloor serverState.plainsBiome))
        send conn packet

    pending <- newTVarIO Nothing
    let initialPlayState = PlayState (Just (VarInt 67)) (ChunkPos 0 0)

    result <-
        liftIO
            $ bracket
                (atomically (onJoin profile serverState entityId outbox))
                (atomically . onLeave serverState)
            $ \player -> do
                putStrLn $ "Entering playLoop for " <> show (player.playerId, player.gameProfile)
                let playEnv = PlayEnv conn pending serverState player
                race
                    (runExceptT (runReaderT (ticker 0) playEnv))
                    (runExceptT (runReaderT (evalStateT playLoop initialPlayState) playEnv))
    either throwError pure (either (fmap absurd) (fmap absurd) result)

onLeave :: ServerState -> Player -> STM ()
onLeave serverState player = do
    unregister serverState.players player

    broadcastPacket serverState.players (RemoveEntities [playerIdToEntityId player.playerId])
    broadcastPacket serverState.players (PlayerInfoRemove [player.gameProfile.uuid])

    announce
        serverState.players
        (gameProfileName player.gameProfile <> " left the MineHraft server :(")

onJoin :: GameProfile -> ServerState -> EntityId -> TBMQueue ByteString -> STM Player
onJoin profile serverState entityId packetQueue = do
    registered <- register profile serverState.players entityId packetQueue

    announce
        serverState.players
        (gameProfileName profile <> " joined the game!! wow how awesome")

    broadcastPacketWhen
        serverState.players
        (\player -> player.playerId /= registered.playerId)
        (playerInfo [registered])

    spawnPacket <- spawnPlayerPacket serverState.playerEntity registered

    broadcastPacketWhen
        serverState.players
        (\player -> player.playerId /= registered.playerId)
        spawnPacket

    -- tell the new player about all the existing players
    others <- filter (\p -> p.playerId /= registered.playerId) . toList <$> readTVar serverState.players

    for_ others (showPlayers serverState.playerEntity [registered]) -- show the newcomer to everyone already online
    showPlayers serverState.playerEntity others registered -- show everyone already online to the newcomer
    pure registered

showPlayers :: Int32 -> [Player] -> Player -> STM ()
showPlayers entityType subjects viewer = do
    queuePacket viewer (playerInfo subjects)
    for_ subjects (spawnPlayerPacket entityType >=> queuePacket viewer)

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

kickClient :: (MonadIO m, MonadError Text m, MonadReader PlayEnv m) => Text -> m Void
kickClient message = do
    conn <- asks (.connection)
    send conn (DisconnectPlayer message)
    throwError "Player kicked, connection closing"

recvPacket :: (MonadReader PlayEnv m, MonadIO m, MonadError Text m) => m (Incoming Play)
recvPacket = asks (.connection) >>= recv

sendPacket :: (MonadReader PlayEnv m, Send p, SendState p ~ Play, MonadIO m, MonadError Text m) => p -> m ()
sendPacket packet =
    asks (.connection)
        >>= (`send` packet)

playLoop :: (MonadIO m, MonadError Text m, MonadReader PlayEnv m, MonadState PlayState m) => m Void
playLoop =
    infinitely
        (recvPacket >>= handlePacket)

handlePacket :: (Monad m, MonadIO m, MonadError Text m, MonadState PlayState m, MonadReader PlayEnv m) => Incoming Play -> m ()
handlePacket = \case
    KeepAliveSB{keepAliveId} -> do
        playEnv <- ask
        matched <- atomically (ackKeepAlive playEnv.pendingKeepAlive keepAliveId)
        unless matched $ throwError ("unexpected keep-alive id: " <> show keepAliveId)
    AcceptTeleportation{..} -> do
        playState <- get
        case playState.pendingTeleport of
            Just expected ->
                if teleportId == expected
                    then do
                        put playState{pendingTeleport = Nothing}
                    else vacuous (kickClient "AcceptTeleportation state mismatch")
            Nothing -> vacuous (kickClient "Unexpected AcceptTeleportation")
    SetPlayerPosition{..} -> updatePlayerPosition x feetY z *> broadcastNewMovement (OnGround `elem` flags)
    SetPlayerRotation{..} -> updatePlayerRotation yaw pitch *> broadcastNewMovement (OnGround `elem` rotationFlags)
    SetPlayerPositionAndRotation{..} ->
        updatePlayerPosition x feetY z
            *> updatePlayerRotation yaw pitch
            *> broadcastNewMovement (OnGround `elem` rotationFlags)
    ClientTickEnd -> pure () -- useless to print it
    PlayerInput inputs -> do
        playEnv <- ask
        let player = playEnv.player

        let isSneaking = InputSneak `elem` inputs

        atomically $ do
            let updateSneakingPacket =
                    SetEntityMetadata
                        (playerIdToEntityId player.playerId)
                        ( EntityMetadata
                            [ SharedFlags := [PressingSneakKey | isSneaking]
                            , PoseKey := if isSneaking then Sneaking else Standing
                            ]
                        )

            wasSneakingBefore <- swapTVar player.isSneaking isSneaking
            when (wasSneakingBefore /= isSneaking) $
                broadcastPacketWhen
                    playEnv.serverState.players
                    (\p -> p.playerId /= player.playerId)
                    updateSneakingPacket
    ChatMessage message -> do
        serverState <- asks (.serverState)
        author <- (.gameProfile) <$> asks (.player)
        atomically $
            announce
                serverState.players
                ("[" <> gameProfileName author <> "] " <> message)
    packet -> print packet
  where
    broadcastNewMovement onGround = do
        playEnv <- ask
        let players = playEnv.serverState.players
        atomically $ broadcastMovement players playEnv.player onGround

    updatePlayerRotation yaw pitch = do
        playEnv <- ask
        atomically $ do
            writeTVar playEnv.player.yaw yaw
            writeTVar playEnv.player.pitch pitch
            writeTVar playEnv.player.headYaw yaw

    updatePlayerPosition x feetY z = do
        let chunkX = floor @_ @Int32 x `shiftR` 4
        let chunkZ = floor @_ @Int32 z `shiftR` 4

        playState <- get
        playEnv <- ask
        let newState = playState{currentChunk = ChunkPos chunkX chunkZ}

        atomically $ writeTVar playEnv.player.position (PlayerPosition x feetY z)

        when (newState.currentChunk /= playState.currentChunk) $ do
            sendPacket (SetCenterChunk newState.currentChunk)
            let (chunksToLoad, chunksToUnload) = chunkChanges 5 playState.currentChunk newState.currentChunk

            for_ chunksToUnload $ \unload ->
                sendPacket (UnloadChunk unload)

            for_ chunksToLoad $ \load ->
                whenJust (chunkData load (chunkWithFloor playEnv.serverState.plainsBiome)) $ \chunk ->
                    sendPacket chunk

broadcastMovement :: TVar (Map PlayerId Player) -> Player -> Bool -> STM ()
broadcastMovement players movingPlayer onGround = do
    pos <- readTVar movingPlayer.position
    yaw <- readTVar movingPlayer.yaw
    headYaw <- readTVar movingPlayer.headYaw
    pitch <- readTVar movingPlayer.pitch

    let teleport =
            TeleportEntity
                (playerIdToEntityId movingPlayer.playerId)
                (Linear pos.x pos.y pos.z)
                yaw
                pitch
                onGround

    let rotatePacket =
            SetHeadRotation
                (playerIdToEntityId movingPlayer.playerId)
                (toAngle headYaw)

    broadcastPacketWhen players (\player -> player.playerId /= movingPlayer.playerId) teleport
    broadcastPacketWhen players (\player -> player.playerId /= movingPlayer.playerId) rotatePacket

announce :: TVar (Map PlayerId Player) -> Text -> STM ()
announce players message = broadcastPacket players (SystemChat message False)

playerInfo :: [Player] -> PlayerInfoUpdate
playerInfo players = AddPlayers (fmap (.gameProfile) players)

spawnPlayerPacket :: Int32 -> Player -> STM SpawnEntity
spawnPlayerPacket entityType player = do
    pos <- readTVar player.position
    yaw <- readTVar player.yaw
    pitch <- readTVar player.pitch
    headYaw <- readTVar player.headYaw
    pure $
        SpawnEntity
            { entityId = VarInt ident
            , entityUUID = player.gameProfile.uuid
            , entityType = VarInt entityType
            , x = pos.x
            , y = pos.y
            , z = pos.z
            , yaw = toAngle yaw
            , headYaw = toAngle headYaw
            , pitch = toAngle pitch
            , velocity = LpVec3 0 0 0
            , entityData = Nothing
            }
  where
    PlayerId (EntityId ident) = player.playerId
