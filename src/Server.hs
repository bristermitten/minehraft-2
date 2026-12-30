module Server where

import Item
import Logging (Logger)
import Packet
import Packet.Types (EntityId (..))
import Player
import World

data ServerState = ServerState
    { players :: PlayerRegistry
    -- ^ the current online players
    , registries :: [RegistryData]
    , tags :: UpdateTags
    , itemBlocks :: Map ItemId BlockStateId
    , playerEntity :: Int32
    , nextEntityId :: TVar EntityId
    -- ^ the contents of this TVar is guaranteed to be an _unused_ entity ID
    , logger :: Logger
    , world :: World
    }

freshEntity :: ServerState -> STM EntityId
freshEntity = allocateEntityId . (.nextEntityId)

allocateEntityId :: TVar EntityId -> STM EntityId
allocateEntityId count = do
    fresh <- readTVar count
    modifyTVar' count (\(EntityId old') -> EntityId (old' + 1))
    pure fresh
