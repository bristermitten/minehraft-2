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
    setBlockInMemoryOnly,
    worldFromChunks,
    takeDirtyChunks,
    markDirty,
) where

import Control.Concurrent.STM (swapTVar)
import Data.Aeson
import Data.Bits (Bits (..))
import Data.IntMap qualified as IntMap
import Data.Map qualified as Map
import Data.Set qualified as Set
import Optics
import Packet.Types

newtype BlockStateId = BlockStateId Int32
    deriving stock (Eq)
    deriving newtype (ToJSON, FromJSON)

blockStateIdVarInt :: Iso' BlockStateId VarInt
blockStateIdVarInt = iso (\(BlockStateId x) -> VarInt x) (\(VarInt x) -> BlockStateId x)

newtype BiomeId = BiomeId Int32
    deriving newtype (Eq, ToJSON, FromJSON)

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
    deriving stock (Eq, Generic)

instance ToJSON ChunkSection
instance FromJSON ChunkSection

newtype Chunk = Chunk [ChunkSection]
    deriving stock (Generic)
    deriving newtype (ToJSON, FromJSON)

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
    , dirtyChunks :: TVar (Set ChunkPos)
    , defaultBiome :: BiomeId
    }

emptyWorld :: BiomeId -> STM World
emptyWorld biome = worldFromChunks biome Map.empty

worldFromChunks :: BiomeId -> Map ChunkPos Chunk -> STM World
worldFromChunks biome initialChunks =
    World <$> newTVar initialChunks <*> newTVar Set.empty <*> pure biome

getChunk :: World -> ChunkPos -> STM Chunk
getChunk World{..} pos = do
    chunks <- readTVar worldChunks
    pure $ fromMaybe (chunkWithFloor defaultBiome) (Map.lookup pos chunks)

setSectionBlock :: Int -> BlockStateId -> ChunkSection -> Maybe ChunkSection
setSectionBlock idx newBlock section
    | getSectionBlock idx section == newBlock = Nothing
    | otherwise = Just $ case section of
        FilledSection base biome ->
            SparseSection base (IntMap.singleton idx newBlock) biome
        SparseSection base edits biome ->
            let edits' =
                    if newBlock == base
                        then IntMap.delete idx edits
                        else IntMap.insert idx newBlock edits
             in if IntMap.null edits'
                    then FilledSection base biome -- no edits so back to original
                    else SparseSection base edits' biome

setChunkBlock :: Position -> BlockStateId -> Chunk -> Maybe Chunk
setChunkBlock pos newBlock (Chunk sections) =
    let sectionIdx = (pos.y + 64) `shiftR` 4
        localIdx = ((pos.y .&. 15) `shiftL` 8) .|. ((pos.z .&. 15) `shiftL` 4) .|. (pos.x .&. 15)
     in Chunk <$> updateAtM sectionIdx (setSectionBlock localIdx newBlock) sections

updateAtM :: Int -> (a -> Maybe a) -> [a] -> Maybe [a]
updateAtM _ _ [] = Nothing
updateAtM i f (s : ss)
    | i < 0 = Nothing
    | i == 0 = (: ss) <$> f s
    | otherwise = (s :) <$> updateAtM (i - 1) f ss

chunkPosOf :: Position -> ChunkPos
chunkPosOf pos =
    ChunkPos
        (lowBits Int32 (pos.x `shiftR` 4))
        (lowBits Int32 (pos.z `shiftR` 4))

getSectionBlock :: Int -> ChunkSection -> BlockStateId
getSectionBlock _ (FilledSection base _) = base
getSectionBlock idx (SparseSection base edits _) = IntMap.findWithDefault base idx edits

-- | Update a block in the 'World', returning True if and only if the block actually changed
setBlockInMemoryOnly :: World -> Position -> BlockStateId -> STM Bool
setBlockInMemoryOnly (World chunksVar dirtyChunks defaultBiome) pos blockState = do
    chunks <- readTVar chunksVar
    let chunkPos = chunkPosOf pos
        chunk = fromMaybe (chunkWithFloor defaultBiome) (Map.lookup chunkPos chunks)
    case setChunkBlock pos blockState chunk of
        Nothing -> pure False
        Just newChunk -> do
            writeTVar chunksVar $! Map.insert chunkPos newChunk chunks
            modifyTVar' dirtyChunks (Set.insert chunkPos)

            pure True

takeDirtyChunks :: World -> STM [(ChunkPos, Chunk)]
takeDirtyChunks World{..} = do
    dirty <- swapTVar dirtyChunks Set.empty
    if Set.null dirty
        then pure []
        else do
            chunks <- readTVar worldChunks
            pure
                [ (pos, chunk)
                | pos <- Set.toList dirty
                , Just chunk <- [Map.lookup pos chunks]
                ]

markDirty :: World -> ChunkPos -> STM ()
markDirty World{dirtyChunks} pos = modifyTVar' dirtyChunks (Set.insert pos)