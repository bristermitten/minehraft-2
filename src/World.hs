module World (
    BlockStateId (..),
    blockStateIdVarInt,
    ChunkPos (..),
    chunkPosFromCoords,
    BiomeId (..),
    ChunkSection (..),
    Chunk (..),
    World,
    air,
    chunkChanges,
    chunksAround,
    getChunk,
    emptyWorld,
    setBlock,
) where

import Data.Bits (Bits (..))
import Data.IntMap qualified as IntMap
import Data.Map qualified as Map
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

chunkPosFromCoords :: Double -> Double -> ChunkPos
chunkPosFromCoords x z = ChunkPos (floor @_ @Int32 x `shiftR` 4) (floor @_ @Int32 z `shiftR` 4)

-- A 16x16x16 cube
data ChunkSection
    = -- | The entire cube is filled with a single block state and biome
      FilledSection BlockStateId BiomeId
    | SparseSection
        -- | the default block the cube should be filled with
        BlockStateId
        -- | overrides keyed by `y << 8 | z << 4 | x`
        (IntMap BlockStateId)
        BiomeId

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

data World = World
    { worldChunks :: TVar (Map ChunkPos Chunk)
    , defaultBiome :: BiomeId
    }

emptyWorld :: BiomeId -> STM World
emptyWorld defaultBiome = flip World defaultBiome <$> newTVar Map.empty

getChunk :: World -> ChunkPos -> STM Chunk
getChunk World{..} pos = do
    chunks <- readTVar worldChunks
    pure $ fromMaybe (chunkWithFloor defaultBiome) (Map.lookup pos chunks)

setSectionBlock :: Int -> BlockStateId -> ChunkSection -> ChunkSection
setSectionBlock idx newBlock section = case section of
    FilledSection base biome
        | newBlock == base -> section
        | otherwise -> SparseSection base (IntMap.singleton idx newBlock) biome
    SparseSection base edits biome ->
        let edits' =
                if newBlock == base
                    then IntMap.delete idx edits -- reset to original
                    else IntMap.insert idx newBlock edits
         in if IntMap.null edits'
                then FilledSection base biome -- back to a basic section
                else SparseSection base edits' biome

setChunkBlock :: Position -> BlockStateId -> Chunk -> Chunk
setChunkBlock pos newBlock (Chunk sections) =
    let sectionIdx = (pos.y + 64) `shiftR` 4
        localIdx = ((pos.y .&. 15) `shiftL` 8) .|. ((pos.z .&. 15) `shiftL` 4) .|. (pos.x .&. 15)
     in Chunk (updateAt sectionIdx (setSectionBlock localIdx newBlock) sections)

updateAt :: Int -> (a -> a) -> [a] -> [a]
updateAt _ _ [] = []
updateAt i f (s : ss)
    | i < 0 = s : ss
    | i == 0 = f s : ss
    | otherwise = s : updateAt (i - 1) f ss

chunkPosOf :: Position -> ChunkPos
chunkPosOf pos =
    ChunkPos
        (lowBits Int32 (pos.x `shiftR` 4))
        (lowBits Int32 (pos.z `shiftR` 4))

setBlock :: World -> Position -> BlockStateId -> STM ()
setBlock (World chunksVar defaultBiome) pos blockState =
    modifyTVar' chunksVar $
        Map.alter
            (Just . setChunkBlock pos blockState . fromMaybe (chunkWithFloor defaultBiome))
            (chunkPosOf pos)
