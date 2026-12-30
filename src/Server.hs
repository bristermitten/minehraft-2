module Server where

import Item
import Packet
import Packet.Types (EntityId (..))
import Player
import World
import Logging (Logger)

data ServerState = ServerState
    { players :: PlayerRegistry
    -- ^ the current online players
    , registries :: [RegistryData]
    , tags :: UpdateTags
    , itemBlocks :: Map ItemId BlockStateId
    , plainsBiome :: BiomeId
    , playerEntity :: Int32
    , nextEntityId :: TVar EntityId
    -- ^ the contents of this TVar is guaranteed to be an _unused_ entity ID
    , logger :: Logger
    }

freshEntity :: ServerState -> STM EntityId
freshEntity = allocateEntityId . (.nextEntityId)

allocateEntityId :: TVar EntityId -> STM EntityId
allocateEntityId count = do
    fresh <- readTVar count
    modifyTVar' count (\(EntityId old') -> EntityId (old' + 1))
    pure fresh
