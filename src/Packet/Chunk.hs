module Packet.Chunk where

import Data.Binary (put)
import Data.Binary.Put
import Data.Bits (Bits (shiftL, (.|.)), (.&.))
import Data.ByteString qualified as BS
import Data.IntMap qualified as IntMap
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
    putSingleValued block
    putSingleValued biome
putSection (SparseSection base edits (BiomeId biome)) = do
    putInt16be (nonAirCount base edits)
    putInt16be 0 -- todo fluids
    putDirectBlocks base edits
    putSingleValued biome

putDirectBlocks :: BlockStateId -> IntMap BlockStateId -> Put
putDirectBlocks base edits = do
    putWord8 16 -- direct palette with 16 bits per entry
    for_ [0, 4 .. 4092] $ \i ->
        putWord64be (pack4 (at i) (at (i + 1)) (at (i + 2)) (at (i + 3)))
  where
    at :: Int -> Word64
    at idx =
        let BlockStateId raw = IntMap.findWithDefault base idx edits
         in lowBits Word64 raw .&. 0xFFFF

    -- pack 4 64-bit data values into the 16 bits per entry
    pack4 :: Word64 -> Word64 -> Word64 -> Word64 -> Word64
    pack4 b0 b1 b2 b3 =
        b0 .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 32) .|. (b3 `shiftL` 48)

nonAirCount :: BlockStateId -> IntMap BlockStateId -> Int16
nonAirCount base edits
    | base == air = unsafeInto @Int16 (IntMap.size (IntMap.filter (/= air) edits))
    | otherwise = unsafeInto @Int16 (4096 - IntMap.size (IntMap.filter (== air) edits))

putSingleValued :: Int32 -> Put
putSingleValued value = do
    putWord8 0 -- 0 bits per entry
    put (VarInt value) -- single valued palette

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
