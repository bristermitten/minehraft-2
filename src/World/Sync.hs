module World.Sync where

import Packet
import Packet.Types.Spatial
import Player
import World

setBlockAndSync :: World -> PlayerRegistry -> Position -> BlockStateId -> STM ()
setBlockAndSync world players pos newBlock = do
    changed <- setBlockInMemoryOnly world pos newBlock
    when changed $
        broadcastPacket players (BlockUpdate pos newBlock)
