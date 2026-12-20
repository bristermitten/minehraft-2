module Player where

import Control.Concurrent.STM.TBMQueue (TBMQueue)
import Packet.Types (GameProfile)

newtype PlayerId = PlayerId Int deriving (Show, Eq, Ord)

data Player = Player
    { playerId :: PlayerId
    , packetSink :: TBMQueue ByteString
    , gameProfile :: GameProfile
    }
