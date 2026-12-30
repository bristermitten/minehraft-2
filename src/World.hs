module World where

import Data.Set qualified as Set
import Optics
import Packet.Types

newtype BlockStateId = BlockStateId Int32 deriving stock (Eq)

blockStateIdVarInt :: Iso' BlockStateId VarInt
blockStateIdVarInt = iso (\(BlockStateId x) -> VarInt x) (\(VarInt x) -> BlockStateId x)

newtype BiomeId = BiomeId Int32

air :: BlockStateId
air = BlockStateId 0

stone :: BlockStateId
stone = BlockStateId 1 -- will 1 be stone? who knows

data ChunkPos
    = ChunkPos {x :: Int32, z :: Int32}
    deriving stock (Eq, Show, Ord)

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

-- >>> chunksAround 1 (ChunkPos 0 0)
-- fromList [ChunkPos {x = -1, z = -1},ChunkPos {x = -1, z = 0},ChunkPos {x = -1, z = 1},ChunkPos {x = 0, z = -1},ChunkPos {x = 0, z = 0},ChunkPos {x = 0, z = 1},ChunkPos {x = 1, z = -1},ChunkPos {x = 1, z = 0},ChunkPos {x = 1, z = 1}]
chunksAround :: Int32 -> ChunkPos -> Set ChunkPos
chunksAround radius center =
    Set.fromList
        [ ChunkPos x z
        | x <- [center.x - radius .. center.x + radius]
        , z <- [center.z - radius .. center.z + radius]
        ]

{- | Returns a "diff" of the chunks around two positions, returning a tuple of (chunks to load, chunks to unload/forget)

 When the two chunks are completely disjoint we load a radius around the new ones and unload a radius of the old ones
>>> length $ fst $ chunkChanges 1 (ChunkPos 0 0) (ChunkPos 100 100)
9
>>> length $ snd $ chunkChanges 1 (ChunkPos 0 0) (ChunkPos 100 100)
9
>>> Set.map (.x) (fst (chunkChanges 1 (ChunkPos 0 0) (ChunkPos 1 0)))
fromList [2]
>>> Set.map (.z) (fst (chunkChanges 1 (ChunkPos 0 0) (ChunkPos 1 0)))
fromList [-1,0,1]
-}
chunkChanges :: Int32 -> ChunkPos -> ChunkPos -> (Set ChunkPos, Set ChunkPos)
chunkChanges radius start end =
    let startR = chunksAround radius start
        endR = chunksAround radius end
     in (Set.difference endR startR, Set.difference startR endR)
