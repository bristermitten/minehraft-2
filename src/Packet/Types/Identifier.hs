module Packet.Types.Identifier (
    Identifier,
    mkIdentifier,
    identifierText,
    identifierPath,
) where

import Data.Aeson (FromJSON (..), FromJSONKey (..), FromJSONKeyFunction (..), withText)
import Data.Binary
import Data.Char (isAsciiLower, isDigit)
import Data.Text qualified as T
import Packet.Types.Wire
import Prelude hiding (get, put)

-- | A namespaced name such as @minecraft:damage_type@.
data Identifier = Identifier
    { namespace :: Text
    , path :: Text
    , encoded :: McString
    -- ^ The encoded @namespace:path@. We compute this ahead of time so that 'put' becomes infallible
    }
    deriving (Eq, Ord, Show)

-- | Create an 'Identifier' from the input, using the @minecraft@ namespace as a default if not present
mkIdentifier :: Text -> Maybe Identifier
mkIdentifier text = do
    (namespace, path) <- case T.splitOn ":" text of
        [path] -> Just ("minecraft", path)
        [namespace, path] -> Just (namespace, path)
        _ -> Nothing
    guard (valid namespaceChar namespace && valid pathChar path)
    Identifier namespace path <$> mcString (namespace <> ":" <> path)
  where
    valid allowed part = not (T.null part) && T.all allowed part
    namespaceChar c = isAsciiLower c || isDigit c || c `elem` ("._-" :: String)
    pathChar c = c == '/' || namespaceChar c

identifierText :: Identifier -> Text
identifierText (Identifier namespace path _) = namespace <> ":" <> path

identifierPath :: Identifier -> Text
identifierPath (Identifier _ path _) = path

instance FromJSON Identifier where
    parseJSON = withText "identifier" parseIdentifierText

instance FromJSONKey Identifier where
    fromJSONKey = FromJSONKeyTextParser parseIdentifierText

parseIdentifierText :: (MonadFail m) => Text -> m Identifier
parseIdentifierText text = maybe (fail ("bad identifier: " <> show text)) pure (mkIdentifier text)

instance Binary Identifier where
    put (Identifier _ _ encoded) = putMcString encoded
    get = getString 32767 >>= maybe (fail "bad identifier") pure . mkIdentifier
