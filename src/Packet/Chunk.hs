module Packet.Chunk where

import Data.Binary (put)
import Data.Binary.Put
import Data.ByteString qualified as BS
import Packet
import Packet.Types
import Witch
import World
import Prelude hiding (put)

data ChunkData
    = ChunkData
        -- | position of the chunk
        ChunkPos
        -- | section byte count
        VarInt
        -- | encoded sections
        ByteString

chunkData :: ChunkPos -> Chunk -> Maybe ChunkData
chunkData pos (Chunk sections) = do
    let bytes = toStrict (runPut (traverse_ putSection sections))
    size <- rightToMaybe (tryInto @Int32 (BS.length bytes))
    pure (ChunkData pos (VarInt size) bytes)

putSection :: ChunkSection -> Put
putSection (FilledSection blockState@(BlockStateId block) (BiomeId biome)) = do
    putInt16be (if blockState == air then 0 else 4096) -- non-air block count
    putInt16be 0 -- todo fluids
    putPalletedContainer block
    putPalletedContainer biome
  where
    putPalletedContainer value =
        putWord8 0 -- 0 bits per entry
            *> put (VarInt value) -- single valued palette

instance Send ChunkData where
    type SendState ChunkData = Play

    putPacket (ChunkData (ChunkPos x z) size bytes) = do
        put (VarInt 0x2E) -- packet id
        putInt32be x
        putInt32be z
        put (VarInt 0) -- heightmaps
        put size -- data size
        putByteString bytes --
        put (VarInt 0) -- block entities
        replicateM_ 6 (put (VarInt 0)) -- light data, 6 empty bitsets/prefixed arrays
