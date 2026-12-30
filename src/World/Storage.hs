module World.Storage where

import Colog
import Control.Concurrent
import Control.Concurrent.Async
import Control.Exception
import Data.Aeson hiding (Error)
import Data.Map qualified as Map
import Data.Text qualified as T
import Logging
import System.Directory
import System.FilePath
import World

chunkMagic :: ByteString
chunkMagic = "MHFT"

formatVersion :: Word16
formatVersion = 1

protocolVersion :: Int32
protocolVersion = 777

chunkFilePath :: FilePath -> ChunkPos -> FilePath
chunkFilePath dir (ChunkPos x z) =
    dir </> (show x <> "_" <> show z) <.> "json"

{- | Turn a filename of e.g. -1_0.json@ into @(-1, 0)@
>>> parseChunkFilename "-1_0.json"
Just (ChunkPos {x = -1, z = 0})
-}
parseChunkFilename :: FilePath -> Maybe ChunkPos
parseChunkFilename file = do
    guard (takeExtension file == ".json")
    case T.splitOn "_" (toText (dropExtension file)) of
        [xTxt, zTxt] -> ChunkPos <$> readMaybe (toString xTxt) <*> readMaybe (toString zTxt)
        _ -> Nothing

data SavedChunk = SavedChunk
    { formatVersion :: Word16
    , protocolVersion :: Int32
    , chunk :: Chunk
    }
    deriving stock (Generic)

instance ToJSON SavedChunk
instance FromJSON SavedChunk

-- | Load all saved chunks from @chunksDir@ into a new 'World'.
loadWorld :: FilePath -> BiomeId -> Logger -> IO World
loadWorld chunksDir defaultBiome logger = do
    exists <- doesDirectoryExist chunksDir
    files <- if exists then listDirectory chunksDir else pure []
    loaded <- catMaybes <$> traverse loadOne files
    logIO logger Info ("Loaded " <> show (length loaded) <> " chunk(s) from " <> toText chunksDir)
    atomically (worldFromChunks defaultBiome (Map.fromList loaded))
  where
    loadOne :: FilePath -> IO (Maybe (ChunkPos, Chunk))
    loadOne file = case parseChunkFilename file of
        Nothing -> pure Nothing
        Just pos -> do
            res <- eitherDecodeFileStrict @SavedChunk (chunksDir </> file)
            case res of
                Left err -> do logIO logger Error ("Failed to load chunk " <> toText file <> ": " <> toText err); pure Nothing
                Right saved -> pure (Just (pos, saved.chunk))

saveChunk :: FilePath -> ChunkPos -> Chunk -> IO ()
saveChunk chunksDir pos chunk = do
    createDirectoryIfMissing True chunksDir
    let finalPath = chunksDir </> (show pos.x <> "_" <> show pos.z) <.> "json"
        tmpPath = finalPath <.> "tmp"
    encodeFile tmpPath (SavedChunk 1 777 chunk)
    renameFile tmpPath finalPath

flushDirtyChunks :: FilePath -> Logger -> World -> IO ()
flushDirtyChunks chunksDir logger world = do
    dirty <- atomically (takeDirtyChunks world)
    unless (null dirty) $ do
        saveRemaining dirty
        logIO logger Info ("Saved " <> show (length dirty) <> " chunk(s)")
  where
    saveRemaining [] = pass
    saveRemaining rest@((pos, chunk) : more) = do
        saveChunk chunksDir pos chunk
            `onException` do
                logIO logger Warning $ "Couldn't save chunk " <> show pos
                atomically (traverse_ (markDirty world . fst) rest) -- if it goes wrong just try again
        saveRemaining more

withWorldAutosave :: FilePath -> Int -> Logger -> World -> IO a -> IO a
withWorldAutosave chunksDir intervalSeconds logger world run =
    withAsync autosaveLoop $ \saver ->
        run `finally` do
            cancel saver
            flushDirtyChunks chunksDir logger world
  where
    autosaveLoop = infinitely $ do
        threadDelay (intervalSeconds * 1_000_000)
        flushDirtyChunks chunksDir logger world
