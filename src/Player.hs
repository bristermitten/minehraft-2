module Player where

import Connection
import Control.Concurrent.STM.TBMQueue (TBMQueue, closeTBMQueue, tryWriteTBMQueue)
import Data.Map.Strict qualified as Map
import Inventory (emptyInventory)
import Packet
import Packet.Types (EntityId, GameProfile)
import Player.State (PlayerState (..))

newtype PlayerId = PlayerId EntityId deriving (Show, Eq, Ord)

playerIdToEntityId :: PlayerId -> EntityId
playerIdToEntityId (PlayerId x) = x

data Player = Player
    { playerId :: PlayerId
    , packetSink :: TBMQueue ByteString
    , gameProfile :: GameProfile
    , position :: TVar PlayerPosition
    , yaw :: TVar Float
    , headYaw :: TVar Float
    , pitch :: TVar Float
    , state :: TVar PlayerState
    }

instance Eq Player where
    (==) = (==) `on` (.playerId)

data PlayerPosition = PlayerPosition
    { x :: Double
    , y :: Double
    , z :: Double
    }
    deriving (Eq, Show)

register :: GameProfile -> TVar (Map PlayerId Player) -> EntityId -> TBMQueue ByteString -> STM Player
register gameProfile playerMap newPlayerId outbox = do
    position <- newTVar (PlayerPosition 0 0 0)
    yaw <- newTVar 0
    headYaw <- newTVar 0
    pitch <- newTVar 0
    playerState <- newTVar (PlayerState{inputFlags = [], inventory = emptyInventory})
    let player = Player (PlayerId newPlayerId) outbox gameProfile position yaw headYaw pitch playerState
    modifyTVar' playerMap (Map.insert (PlayerId newPlayerId) player)
    pure player

unregister :: TVar (Map PlayerId Player) -> Player -> STM ()
unregister players player =
    modifyTVar' players (Map.delete player.playerId)

broadcastPacket :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> p -> STM ()
broadcastPacket playerMap = broadcastPacketWhen playerMap (const True)

broadcastPacketWhen :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> (Player -> Bool) -> p -> STM ()
broadcastPacketWhen playerMap condition contents = broadcastPacketsWhen playerMap (\player -> if condition player then Just contents else Nothing)

broadcastPackets :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> (Player -> p) -> STM ()
broadcastPackets playerMap packetFunction = broadcastPacketsWhen playerMap (Just . packetFunction)

broadcastMultiPacketsIf :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> (Player -> Bool) -> ([Player] -> p) -> STM ()
broadcastMultiPacketsIf playerMap condition packetFor = do
    r <- filter condition . toList <$> readTVar playerMap
    let packet = packetFor r
    for_ r $ \target -> queuePacket target packet

broadcastPacketsIf :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> (Player -> Bool) -> (Player -> p) -> STM ()
broadcastPacketsIf playerMap condition packetFor =
    broadcastPacketsWhen
        playerMap
        (\player -> if condition player then Just (packetFor player) else Nothing)

broadcastPacketsWhen :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> (Player -> Maybe p) -> STM ()
broadcastPacketsWhen playerMap packetFor = do
    readTVar playerMap >>= traverse_ (\player -> for_ (packetFor player) (queuePacket player))

queuePacket :: (Send p, SendState p ~ Play) => Player -> p -> STM ()
queuePacket player packet =
    case encodePacket packet of
        Left _ -> disconnect
        Right encoded ->
            tryWriteTBMQueue player.packetSink encoded >>= \case
                Just False -> disconnect -- queue full
                _ -> pure () -- written successfully, or already closed
  where
    disconnect = closeTBMQueue player.packetSink
