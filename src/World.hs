module World where

newtype BlockStateId = BlockStateId Int32 deriving (Eq)

newtype BiomeId = BiomeId Int32

air :: BlockStateId
air = BlockStateId 0

stone = BlockStateId 1 -- will 1 be stone? who knows

data ChunkPos
    = ChunkPos
        -- | x
        Int32
        -- | z
        Int32

-- A 16x16x16 cube
data ChunkSection
    = -- | The entire cube is filled with a single block state and biome
      FilledSection BlockStateId BiomeId

newtype Chunk = Chunk [ChunkSection]

emptyChunk :: BiomeId -> Chunk
emptyChunk biome = Chunk (replicate 24 (FilledSection air biome))

chunkWithFloor :: BiomeId -> Chunk
chunkWithFloor biome = Chunk (replicate 7 airSection <> [stoneSection] <> replicate 16 airSection)
  where
    airSection = FilledSection air biome
    stoneSection = FilledSection stone biome
