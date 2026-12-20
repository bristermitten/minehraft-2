module Player where

import Connection
import Control.Concurrent.STM.TBMQueue (TBMQueue, tryWriteTBMQueue)
import Data.Map.Strict qualified as Map
import Packet
import Packet.Types (GameProfile)

newtype PlayerId = PlayerId Int32 deriving (Show, Eq, Ord)

data Player = Player
    { playerId :: PlayerId
    , packetSink :: TBMQueue ByteString
    , gameProfile :: GameProfile
    }

register :: GameProfile -> TVar (Map PlayerId Player) -> TBMQueue ByteString -> STM Player
register gameProfile playerMap outbox = do
    currentPlayers <- readTVar playerMap
    let newPlayerId = maybe (PlayerId 1) (next . fst) (Map.lookupMax currentPlayers)
          where
            next (PlayerId n) = PlayerId (n + 1)
    let player = Player newPlayerId outbox gameProfile
    modifyTVar' playerMap (Map.insert newPlayerId player)
    pure player

unregister :: TVar (Map PlayerId Player) -> Player -> STM ()
unregister players player =
    modifyTVar' players (Map.delete player.playerId)

broadcastPacket :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> p -> STM (Either Text ())
broadcastPacket playerMap = broadcastPacketWhen playerMap (const True)

broadcastPacketWhen :: (Send p, SendState p ~ Play) => TVar (Map PlayerId Player) -> (Player -> Bool) -> p -> STM (Either Text ())
broadcastPacketWhen playerMap condition contents = do
    players <- readTVar playerMap
    case encodePacket contents of
        Right encoded -> do
            for_ players $ \player ->
                when (condition player) $
                    void $
                        tryWriteTBMQueue player.packetSink encoded
            pure (Right ())
        Left e -> pure (Left e)
