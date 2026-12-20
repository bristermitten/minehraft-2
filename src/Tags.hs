{-# LANGUAGE OverloadedStrings #-}

{- | Parses the tag files fetched by @vanilla-server/clone.sh@ and resolves
their names to numeric IDs. For example,
@vanilla\/data\/minecraft\/tags\/block\/infiniburn_end.json@ lists a tag to
include and a block:

> {"values": ["#minecraft:infiniburn_overworld", "minecraft:bedrock"]}

which we resolve to @[334, 729, 36]@: the two blocks in @infiniburn_overworld@,
then @bedrock@.

We retrieve the ID mappings from @generated\/reports\/registries.json@ for built-in registries, and
from positions in the loaded 'Registry' lists for synced ones.
-}
module Tags (TagName (..), TagIds, loadTags, builtInIds, entryId, Ids) where

import Control.Monad.Error.Class
import Data.Aeson (FromJSON (..), FromJSONKey, eitherDecodeFileStrict, withText)
import Data.Aeson.Types (Value (String))
import Data.Binary (Binary)
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Packet.Types
import Registry
import System.Directory (doesDirectoryExist)
import System.FilePath ((<.>), (</>))

newtype TagFile = TagFile {values :: [Member]}
    deriving (Generic)

instance FromJSON TagFile

-- | A built-in registry, i.e. one entry of the @registries.json@ contents.
newtype BuiltIn = BuiltIn {entries :: Map EntryName BuiltInEntry}
    deriving (Generic)

instance FromJSON BuiltIn

newtype BuiltInEntry = BuiltInEntry {protocol_id :: Int32}
    deriving (Generic)

instance FromJSON BuiltInEntry

-- | The name of a registry entry, such as @minecraft:lava@.
newtype EntryName = EntryName Identifier
    deriving newtype (Eq, Ord, FromJSON, FromJSONKey)

-- | The name of a tag, such as @minecraft:is_fire@.
newtype TagName = TagName Identifier
    deriving newtype (Show, Eq, Ord, FromJSON, Binary)

-- | The numeric protocol ID of each entry in a registry.
type Ids = Map EntryName Int32

-- | One value in a tag file
data Member
    = -- | a normal entry
      EntryRef EntryName
    | -- | a @#@ reference to another tag
      TagRef TagName

instance FromJSON Member where
    parseJSON = withText "tag member" $ \text -> case T.stripPrefix "#" text of
        Just tag -> TagRef <$> parseJSON (String tag)
        Nothing -> EntryRef <$> parseJSON (String text)

-- | The members of each tag in one registry, as numeric protocol IDs.
type TagIds = Map TagName [Int32]

-- | The tags of every registry.
loadTags ::
    (MonadIO m, MonadError Text m) =>
    -- | The extracted @data@ directory
    FilePath ->
    {- | the built in ids from 'builtInIds'
    | The registries, which should be sourced from the same @data@ directory ('loadRegistries')
    -}
    Map Identifier Ids ->
    [Registry] ->
    m (Map Identifier TagIds)
loadTags dataDir builtIn synced = do
    Map.filter (not . Map.null) <$> Map.traverseWithKey readRegistryTags (syncedIds synced <> builtIn)
  where
    readRegistryTags registry ids = do
        tags <- readTags (tagDirectory registry)
        liftEither . first ((identifierText registry <> ": ") <>) $ resolveIds ids tags

    tagDirectory registry = dataDir </> "minecraft" </> "tags" </> toString (identifierPath registry)

entryId ::
    -- | registry id
    Identifier ->
    -- | entry id
    Identifier ->
    -- | ids to search
    Map Identifier Ids ->
    Maybe Int32
entryId registry entry registries =
    Map.lookup registry registries >>= Map.lookup (EntryName entry)

-- | A synced entry's number is its position in the Registry Data we send.
syncedIds :: [Registry] -> Map Identifier Ids
syncedIds = Map.fromList . map positionIds
  where
    positionIds (Registry name names) = (name, Map.fromList (zip (map EntryName names) [0 ..]))

-- | A built-in entry's number is listed in @registries.json@.
builtInIds ::
    (MonadIO m, MonadError Text m) =>
    -- | The data generator's @registries.json@
    FilePath ->
    m (Map Identifier Ids)
builtInIds reportPath =
    fmap (fmap (.protocol_id) . (.entries)) <$> decodeFile @(Map Identifier BuiltIn) reportPath

-- | The tag files of one registry, which is empty if it has no tag folder.
readTags ::
    (MonadIO m, MonadError Text m) =>
    -- | One registry's tag folder, such as @data\/minecraft\/tags\/block@
    FilePath ->
    m (Map TagName [Member])
readTags dir = do
    exists <- liftIO (doesDirectoryExist dir)
    names <- if exists then liftIO (entryNames dir) else pure []
    Map.fromList <$> forM names readTag
  where
    readTag name = do
        file <- decodeFile @TagFile (dir </> toString name <.> "json")
        (,file.values) . TagName <$> parseIdentifier name

-- | Resolve the IDs in every tag, following references to other tags.
resolveIds ::
    -- | The registry's entry IDs
    Ids ->
    -- | The registry's tags, as read from their files by 'readTags'
    Map TagName [Member] ->
    Either Text TagIds
resolveIds ids tags = foldlM add Map.empty sortedSCCs
  where
    sortedSCCs = stronglyConnComp (node <$> Map.toList tags)

    node (tag, members) = ((tag, members), tag, mapMaybe referencedTag members)

    referencedTag (TagRef tag) = Just tag
    referencedTag (EntryRef _) = Nothing

    add done (AcyclicSCC (tag, members)) = do
        found <- traverse (lookupMember done) members
        pure (Map.insert tag (ordNub (concat found)) done)
    add _ cyclic =
        Left ("tags refer to each other: " <> unwords (tagText . fst <$> flattenSCC cyclic))

    lookupMember done (TagRef tag) = maybeToRight ("unknown tag " <> tagText tag) (Map.lookup tag done)
    lookupMember _ (EntryRef entry@(EntryName name)) =
        maybeToRight ("unknown entry " <> identifierText name) (one <$> Map.lookup entry ids)

    tagText (TagName name) = identifierText name

-- | Parse a JSON file or throw an error on failure
decodeFile ::
    forall a m.
    (FromJSON a, MonadIO m, MonadError Text m) =>
    -- | The file to read
    FilePath ->
    m a
decodeFile path =
    liftIO (eitherDecodeFileStrict path)
        >>= either (\err -> throwError (toText (path <> ": " <> err))) pure
