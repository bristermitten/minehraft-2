module Server where

import Packet
import Player
import World

data ServerState = ServerState
    { players :: TVar (Map PlayerId Player)
    , registries :: [RegistryData]
    , tags :: UpdateTags
    , plainsBiome :: BiomeId
    }
