module Play.Join (
    onJoin,
    onLeave,
    announce,
) where

import Control.Concurrent.STM.TBMQueue
import Packet (PlayerInfoRemove (PlayerInfoRemove), PlayerInfoUpdate (..), RemoveEntities (RemoveEntities), SpawnEntity (..), SystemChat (..))
import Packet.Types
import Player
import Player.Sync (showAppearance)
import Server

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
    traverse_ (showPlayer entityType viewer) subjects

showPlayer :: Int32 -> Player -> Player -> STM ()
showPlayer entityType viewer subject = do
    spawnPlayerPacket entityType subject >>= queuePacket viewer
    showAppearance viewer subject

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
