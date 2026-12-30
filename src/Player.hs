{-# LANGUAGE NoFieldSelectors #-}

module Player where

import Connection (encodePacket)
import Control.Concurrent.STM.TBMQueue (TBMQueue, closeTBMQueue, tryWriteTBMQueue)
import Data.Map.Strict qualified as Map
import Data.UUID (UUID)
import Inventory (emptyInventory)
import Packet (Play, Send (SendState))
import Packet.Types (EntityId, GameProfile)
import Packet.Types.Profile (GameProfile (..))
import Player.State (PlayerPosition (PlayerPosition), PlayerState (..))

newtype PlayerId = PlayerId EntityId deriving stock (Show, Eq, Ord)

playerIdToEntityId :: PlayerId -> EntityId
playerIdToEntityId (PlayerId x) = x

-- A player who is actively connected & online
data Player
    = Player
    { playerId :: PlayerId
    , packetSink :: TBMQueue ByteString
    , gameProfile :: GameProfile
    , state :: TVar PlayerState
    }
    deriving stock (Generic)

instance Eq Player where
    (==) = (==) `on` (.playerId)

data PlayerEntry
    = Online Player
    | Offline PlayerState

data RegistryTable = RegistryTable
    { byUuid :: Map UUID PlayerEntry
    , byPlayerId :: Map PlayerId UUID
    -- ^ Secondary index for faster lookup by PlayerId.
    }

newtype PlayerRegistry = PlayerRegistry (TVar RegistryTable)

newPlayerRegistry :: IO PlayerRegistry
newPlayerRegistry = PlayerRegistry <$> newTVarIO (RegistryTable Map.empty Map.empty)

onlinePlayers :: PlayerRegistry -> STM [Player]
onlinePlayers (PlayerRegistry tableVar) =
    mapMaybe toOnline . toList . (.byUuid) <$> readTVar tableVar
  where
    toOnline (Online p) = Just p
    toOnline (Offline _) = Nothing

newtype PlayerOperationException
    = AlreadyOnline UUID
    deriving stock (Show)
instance Exception PlayerOperationException

register ::
    GameProfile ->
    PlayerRegistry ->
    EntityId ->
    TBMQueue ByteString ->
    STM Player
register profile (PlayerRegistry tableVar) entityId outbox = do
    table <- readTVar tableVar
    initialState <- case Map.lookup profile.uuid table.byUuid of
        Just (Online _) -> throwSTM (AlreadyOnline profile.uuid)
        Just (Offline saved) -> pure saved{inputFlags = []}
        Nothing ->
            pure
                PlayerState
                    { inputFlags = []
                    , position = defaultPosition
                    , inventory = emptyInventory
                    }

    stateVar <- newTVar initialState
    let pid = PlayerId entityId
        player =
            Player
                { playerId = pid
                , packetSink = outbox
                , gameProfile = profile
                , state = stateVar
                }

    writeTVar
        tableVar
        table
            { byUuid = Map.insert profile.uuid (Online player) table.byUuid
            , byPlayerId = Map.insert pid profile.uuid table.byPlayerId
            }
    pure player
  where
    defaultPosition = PlayerPosition 0 64 0 0 0 0

-- | Unregister (log out) a player, preserving their final 'PlayerState' as an 'Offline'
unregister :: PlayerRegistry -> Player -> STM ()
unregister (PlayerRegistry tableVar) player = do
    table <- readTVar tableVar
    case Map.lookup player.gameProfile.uuid table.byUuid of
        Just (Online current) | current.playerId == player.playerId -> do
            savedState <- readTVar current.state
            writeTVar
                tableVar
                table
                    { byUuid = Map.insert player.gameProfile.uuid (Offline savedState) table.byUuid
                    , byPlayerId = Map.delete player.playerId table.byPlayerId
                    }
        _ -> pass

broadcastPacket :: (Send p, SendState p ~ Play) => PlayerRegistry -> p -> STM ()
broadcastPacket registry = broadcastPacketWhen registry (const True)

broadcastPacketWhen :: (Send p, SendState p ~ Play) => PlayerRegistry -> (Player -> Bool) -> p -> STM ()
broadcastPacketWhen registry condition contents =
    broadcastPacketsWhen registry (\player -> if condition player then Just contents else Nothing)

broadcastPackets :: (Send p, SendState p ~ Play) => PlayerRegistry -> (Player -> p) -> STM ()
broadcastPackets registry packetFor = broadcastPacketsWhen registry (Just . packetFor)

broadcastPacketsIf :: (Send p, SendState p ~ Play) => PlayerRegistry -> (Player -> Bool) -> (Player -> p) -> STM ()
broadcastPacketsIf registry condition packetFor =
    broadcastPacketsWhen
        registry
        (\player -> if condition player then Just (packetFor player) else Nothing)

broadcastPacketsWhen :: (Send p, SendState p ~ Play) => PlayerRegistry -> (Player -> Maybe p) -> STM ()
broadcastPacketsWhen registry packetFor =
    onlinePlayers registry >>= traverse_ (\player -> for_ (packetFor player) (queuePacket player))

queuePacket :: (Send p) => Player -> p -> STM ()
queuePacket player packet =
    case encodePacket packet of
        Left _ -> disconnect
        Right encoded ->
            tryWriteTBMQueue player.packetSink encoded >>= \case
                Just False -> disconnect -- queue full
                _ -> pure () -- written successfully, or already closed
  where
    disconnect = closeTBMQueue player.packetSink
