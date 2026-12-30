module Play.Handler (
    handlePacket,
) where

import Colog
import Control.Monad.Error.Class
import Data.Bits (Bits (..))
import Data.Map qualified as Map
import Inventory
import Item
import Logging (logIO, logSTM)
import Packet (AcknowledgeBlockChange (..), BlockUpdate (..), Hand (..), Incoming (..), Play, PlayerActionStatus (..), PositionPath (..), SetCenterChunk (..), SetHeadRotation (SetHeadRotation), SetMovementFlag (OnGround), SwingAnimation (SwingAnimation), SwingAnimationType (SwingWhack), TeleportEntity (..), UnloadChunk (..), blockFaceOffsetPosition)
import Packet.Chunk (chunkData)
import Packet.Types
import Play.Env
import Play.Join (announce)
import Play.KeepAlive (ackKeepAlive)
import Player
import Player.State
import Player.Sync (modifyAndSync)
import Server
import World

handlePacket :: (MonadIO m, MonadError Text m, MonadState PlayState m, MonadReader PlayEnv m) => Incoming Play -> m ()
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
    Punch -> do
        playEnv <- ask
        let player = playEnv.player
        let packet =
                SwingAnimation
                    (playerIdToEntityId player.playerId)
                    MainHand
                    SwingWhack
                    (VarInt 5)
        atomically $ broadcastPacketWhen playEnv.serverState.players (/= player) packet
    ClientTickEnd -> pure () -- useless to print it
    Attack target -> do
        player <- asks (.player)
        serverState <- asks (.serverState)
        atomically $
            announce serverState.players (show player.gameProfile.username <> " attacked " <> show target)
    PlayerInput inputs -> do
        playEnv <- ask
        let player = playEnv.player
        atomically (modifyAndSync playEnv.serverState.players player (applyInput inputs))
    ChatMessage message -> do
        serverState <- asks (.serverState)
        author <- (.gameProfile) <$> asks (.player)
        atomically $
            announce
                serverState.players
                ("[" <> gameProfileName author <> "] " <> message)
    SetCreativeModeSlot slot item -> do
        case parseCreativeSlot slot of
            Nothing -> vacuous $ kickClient "Invalid Creative Slot"
            Just DropItem -> vacuous $ kickClient "Sorry idk how to handle DropItem yet"
            Just (PutInSlot slot') -> do
                playEnv <- ask
                atomically $
                    modifyAndSync
                        playEnv.serverState.players
                        playEnv.player
                        (\s -> s{inventory = setSlot slot' item s.inventory})
    SetCarriedItem slot -> do
        case mkHotbarSlot slot of
            Nothing -> vacuous $ kickClient "Bad hotbar slot"
            Just hotbarSlot -> do
                playEnv <- ask
                atomically $
                    modifyAndSync
                        playEnv.serverState.players
                        playEnv.player
                        (\s -> s{inventory = selectHotbar hotbarSlot s.inventory})
    UseItemOn{hand, location, face, sequence = seqId} -> do
        playEnv <- ask
        let targetPos = blockFaceOffsetPosition face location
        atomically $ do
            pState <- readTVar playEnv.player.state
            let usedItem = case hand of
                    MainHand -> heldItem pState.inventory
                    OffHand -> Map.lookup Offhand pState.inventory.slots

            case usedItem >>= (\stack -> Map.lookup stack.itemId playEnv.serverState.itemBlocks) of
                Just blockState -> do
                    setBlock playEnv.serverState.world targetPos blockState
                    broadcastPacket
                        playEnv.serverState.players
                        (BlockUpdate targetPos blockState)
                Nothing -> logSTM playEnv.logger Warning ("Player used non-block item: " <> show usedItem)

            queuePacket playEnv.player (AcknowledgeBlockChange seqId)
    PlayerAction{actionStatus, location, actionSequence} -> do
        playEnv <- ask
        atomically $ do
            when (actionStatus == StartDigging) $ do
                setBlock playEnv.serverState.world location air
                broadcastPacket playEnv.serverState.players (BlockUpdate location air)
            queuePacket playEnv.player (AcknowledgeBlockChange actionSequence)
    packet -> do
        playEnv <- ask
        logIO playEnv.logger Warning ("Unhandled packet " <> show packet)
  where
    broadcastNewMovement onGround = do
        playEnv <- ask
        let players = playEnv.serverState.players
        atomically $ broadcastMovement players playEnv.player onGround

    updatePlayerRotation yaw pitch = do
        playEnv <- ask
        atomically $ do
            modifyTVar'
                playEnv.player.state
                (\s -> s{position = s.position{Player.State.yaw = yaw, pitch = pitch, headYaw = yaw}})

    updatePlayerPosition x feetY z = do
        let chunkX = floor @_ @Int32 x `shiftR` 4
        let chunkZ = floor @_ @Int32 z `shiftR` 4

        playState <- get
        playEnv <- ask

        atomically $
            modifyTVar'
                playEnv.player.state
                ( \s ->
                    s{position = s.position{Player.State.x = x, y = feetY, z = z}}
                )

        let newState = playState{currentChunk = ChunkPos chunkX chunkZ}
        put newState

        when (newState.currentChunk /= playState.currentChunk) $ do
            logIO playEnv.logger Debug ("Moving to chunk " <> show (chunkX, chunkZ))

            sendPacket (SetCenterChunk newState.currentChunk)
            let (chunksToLoad, chunksToUnload) = chunkChanges 5 playState.currentChunk newState.currentChunk

            logIO playEnv.logger Debug ("Updated chunks: " <> show (chunksToLoad, chunksToUnload))
            for_ chunksToUnload $ \unload ->
                sendPacket (UnloadChunk unload)

            for_ chunksToLoad $ \load -> do
                chunk <- atomically $ getChunk playEnv.serverState.world load
                whenJust (chunkData load chunk) sendPacket

broadcastMovement :: PlayerRegistry -> Player -> Bool -> STM ()
broadcastMovement players movingPlayer onGround = do
    pState <- readTVar movingPlayer.state
    let PlayerPosition{..} = pState.position

    let teleport =
            TeleportEntity
                (playerIdToEntityId movingPlayer.playerId)
                (Linear x y z)
                yaw
                pitch
                onGround

    let rotatePacket =
            SetHeadRotation
                (playerIdToEntityId movingPlayer.playerId)
                (toAngle headYaw)

    broadcastPacketWhen players (\player -> player.playerId /= movingPlayer.playerId) teleport
    broadcastPacketWhen players (\player -> player.playerId /= movingPlayer.playerId) rotatePacket
