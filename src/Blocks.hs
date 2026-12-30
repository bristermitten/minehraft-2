module Blocks where

import Control.Monad.Error.Class
import Data.Aeson
import Data.Map qualified as Map
import Item
import Packet.Types
import Tags
import World

newtype BlockReport = BlockReport
    { states :: [BlockStateEntry]
    }

instance FromJSON BlockReport where
    parseJSON = withObject "BlockReport" $ \obj ->
        BlockReport <$> obj .: "states"

data BlockStateEntry = BlockStateEntry
    { stateId :: Int32
    , isDefault :: Bool
    }

instance FromJSON BlockStateEntry where
    parseJSON = withObject "BlockStateEntry" $ \obj ->
        BlockStateEntry
            <$> obj .: "id"
            <*> obj .:? "default" .!= False

defaultStateId :: BlockReport -> Maybe BlockStateId
defaultStateId report =
    BlockStateId . (.stateId) <$> find (.isDefault) report.states

-- | Map each block item's protocol ItemId to that block's default BlockStateId.
loadItemBlockStates ::
    (MonadIO m, MonadError Text m) =>
    FilePath ->
    Map Identifier Ids ->
    m (Map ItemId BlockStateId)
loadItemBlockStates blocksPath builtIn = do
    itemRegistry <- maybe (throwError "bad identifier: minecraft:item") pure (mkIdentifier "minecraft:item")
    report <-
        liftIO (eitherDecodeFileStrict @(Map Identifier BlockReport) blocksPath)
            >>= either (\err -> throwError (toText (blocksPath <> ": " <> err))) pure

    pure $
        Map.fromList
            [ (ItemId rawItemId, blockState)
            | (blockIdent, blockReport) <- Map.toList report
            , Just blockState <- [defaultStateId blockReport]
            , Just rawItemId <- [entryId itemRegistry blockIdent builtIn]
            ]
