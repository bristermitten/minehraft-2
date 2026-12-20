module Server where
import Player
import Packet
import World


data ServerState = ServerState
    { players :: TVar (Map PlayerId Player)
    , registries :: [RegistryData]
    , tags :: UpdateTags
    , plainsBiome :: BiomeId
    }