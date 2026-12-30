module Play.Join (
    onJoin,
    onLeave,
    announce,
) where

import Control.Concurrent.STM.TBMQueue (TBMQueue)
import Packet (PlayerInfoRemove (PlayerInfoRemove), PlayerInfoUpdate (..), RemoveEntities (RemoveEntities), SpawnEntity (..), SystemChat (..))
import Packet.Types (
    EntityId (..),
    GameProfile (uuid),
    LpVec3 (LpVec3),
    VarInt (VarInt),
    gameProfileName,
    toAngle,
 )
import Player (Player (..), PlayerId (PlayerId), PlayerRegistry, broadcastPacket, broadcastPacketWhen, onlinePlayers, playerIdToEntityId, queuePacket, register, unregister)
import Player.State (PlayerPosition (..), PlayerState (..))
import Player.Sync (showAppearance, syncSelf)
import Server (ServerState (playerEntity, players))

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
    others <- filter (/= registered) <$> onlinePlayers serverState.players

    for_ others (showPlayers serverState.playerEntity [registered]) -- show the newcomer to everyone already online
    showPlayers serverState.playerEntity others registered -- show everyone already online to the newcomer
    syncSelf registered
    pure registered

showPlayers :: Int32 -> [Player] -> Player -> STM ()
showPlayers entityType subjects viewer = do
    queuePacket viewer (playerInfo subjects)
    traverse_ (showPlayer entityType viewer) subjects

showPlayer :: Int32 -> Player -> Player -> STM ()
showPlayer entityType viewer subject = do
    spawnPlayerPacket entityType subject >>= queuePacket viewer
    showAppearance viewer subject

announce :: PlayerRegistry -> Text -> STM ()
announce players message = broadcastPacket players (SystemChat message False)

playerInfo :: [Player] -> PlayerInfoUpdate
playerInfo players = AddPlayers (fmap (.gameProfile) players)

spawnPlayerPacket :: Int32 -> Player -> STM SpawnEntity
spawnPlayerPacket entityType player = do
    pState <- readTVar player.state
    let PlayerPosition{..} = pState.position
    pure $
        SpawnEntity
            { entityId = VarInt ident
            , entityUUID = player.gameProfile.uuid
            , entityType = VarInt entityType
            , x = x
            , y = y
            , z = z
            , yaw = toAngle yaw
            , headYaw = toAngle headYaw
            , pitch = toAngle pitch
            , velocity = LpVec3 0 0 0
            , entityData = Nothing
            }
  where
    PlayerId (EntityId ident) = player.playerId
