module Packet.Types.PluginMessage (
    PluginMessage (..),
    getPluginMessage,
) where

import Data.Binary
import Data.Binary.Get (getRemainingLazyByteString)
import Data.ByteString qualified as BS
import Packet.Types.Wire (BoundedText, getString)
import Prelude hiding (get, put)

data PluginMessage
    = Brand (BoundedText 32767)
    | -- | not technically vanilla but easy enough to handle
      Register [ByteString]
    | OtherPM Text ByteString
    deriving (Show)

getPluginMessage :: Get PluginMessage
getPluginMessage = do
    channel <- getString 32767
    case channel of
        "minecraft:brand" -> do
            body <- get @(BoundedText 32767)
            pure (Brand body)
        "minecraft:register" -> do
            body <- getRest
            let channels = filter (not . BS.null) $ BS.split 0 body
            pure (Register channels)
        _ -> OtherPM channel <$> getRest
  where
    getRest = do
        body <- toStrict <$> getRemainingLazyByteString
        when (BS.length body > 32767) $ fail "plugin message too large"
        pure body
