module Item where

import Data.Binary
import Data.Binary.Get (getRemainingLazyByteString)
import Packet.Types
import Prelude hiding (get, put)
import Data.Binary.Put (putByteString)

newtype ItemId = ItemId Int32
    deriving (Eq, Ord, Show)

data ItemData
    = EmptyItemData
    | OtherItemData Int32 Int32 ByteString
    deriving (Eq, Show)

getItemData :: Get ItemData
getItemData = do
    VarInt positiveCount <- get @VarInt
    VarInt negativeCount <- get @VarInt
    if positiveCount == 0 && negativeCount == 0
        then pure EmptyItemData
        else OtherItemData positiveCount negativeCount . toStrict <$> getRemainingLazyByteString

putItemData :: ItemData -> Put
putItemData EmptyItemData = do
    put (VarInt 0)
    put (VarInt 0)
putItemData (OtherItemData positiveCount negativeCount raw) = do
    put (VarInt positiveCount)
    put (VarInt negativeCount)
    putByteString raw

-- | A non-empty stack of items.
data ItemStack = ItemStack
    { itemId :: ItemId
    , count :: Int32
    , itemData :: ItemData
    }
    deriving (Eq, Show)


putSlot :: Maybe ItemStack -> Put
putSlot Nothing = put (VarInt 0)
putSlot (Just (ItemStack (ItemId rawId) count itemData)) = do
    put (VarInt count)
    put (VarInt rawId)
    putItemData itemData



getSlot :: Get (Maybe ItemStack)
getSlot = do
    VarInt count <- get @VarInt
    if count <= 0
        then pure Nothing
        else do
            VarInt rawId <- get @VarInt
            Just . ItemStack (ItemId rawId) count <$> getItemData