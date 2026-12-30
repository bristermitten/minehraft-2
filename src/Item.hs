module Item where


newtype ItemId = ItemId Int32
    deriving (Eq, Ord, Show)

data ItemData
    = EmptyItemData
    | OtherItemData ByteString
    deriving (Eq, Show)


-- | A non-empty stack of items.
data ItemStack = ItemStack
    { itemId :: ItemId
    , count :: Int32
    , itemData :: ItemData
    }
    deriving (Eq, Show)
