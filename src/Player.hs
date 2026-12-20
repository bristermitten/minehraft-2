module Player where

import Connection
import Control.Concurrent.STM.TBMQueue (TBMQueue, tryWriteTBMQueue)
import Data.Map.Strict qualified as Map
import Packet
import Packet.Types (GameProfile)

newtype PlayerId = PlayerId Int deriving (Show, Eq, Ord)

data Player = Player
    { playerId :: PlayerId
    , packetSink :: TBMQueue ByteString
    , gameProfile :: GameProfile
    }

register :: GameProfile -> TVar (Map PlayerId Player) -> TBMQueue ByteString -> STM Player
register gameProfile playerMap outbox = do
    currentPlayers <- readTVar playerMap
    let newPlayerId = maybe (PlayerId 0) (next . fst) (Map.lookupMax currentPlayers)
          where
            next (PlayerId n) = PlayerId (n + 1)
    let player = Player newPlayerId outbox gameProfile
    modifyTVar' playerMap (Map.insert newPlayerId player)
    pure player

unregister :: TVar (Map PlayerId Player) -> Player -> STM ()
unregister players player =
    modifyTVar' players (Map.delete player.playerId)

broadcastPacket :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> p -> STM (Either Text ())
broadcastPacket playerMap contents = do
    players <- readTVar playerMap
    case encodePacket contents of
        Right encoded -> do
            for_ players $ \player ->
                tryWriteTBMQueue player.packetSink encoded
            pure (Right ())
        Left e -> pure (Left e)
