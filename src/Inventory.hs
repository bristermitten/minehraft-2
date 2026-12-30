module Inventory where

import Data.Map qualified as Map
import Item

data Inventory = Inventory
    { slots :: Map InventorySlot ItemStack
    , selectedSlot :: HotbarSlot
    }
    deriving stock (Eq, Show)

heldItem :: Inventory -> Maybe ItemStack
heldItem inv = Map.lookup (Hotbar inv.selectedSlot) inv.slots

emptyInventory :: Inventory
emptyInventory = Inventory mempty (HotbarSlot 0)

newtype HotbarSlot = HotbarSlot Word16
    deriving stock (Eq, Ord, Show)

mkHotbarSlot :: Word16 -> Maybe HotbarSlot
mkHotbarSlot n
    | n >= 0 && n <= 8 = Just (HotbarSlot n)
    | otherwise = Nothing

data InventorySlot
    = CraftingOutput
    | CraftingInput Int -- 0..3
    | Armor ArmorSlot
    | MainInventory Int -- 0..26
    | Hotbar HotbarSlot
    | Offhand
    deriving stock (Eq, Ord, Show)

data ArmorSlot = Helmet | Chestplate | Leggings | Boots
    deriving stock (Eq, Ord, Show, Enum, Bounded)

data CreativeSlotTarget
    = DropItem
    | PutInSlot InventorySlot
    deriving stock (Eq, Show)

parseCreativeSlot :: Int16 -> Maybe CreativeSlotTarget
parseCreativeSlot (-1) = Just DropItem
parseCreativeSlot 0 = Just (PutInSlot CraftingOutput)
parseCreativeSlot n
    | n >= 1 && n <= 4 = Just (PutInSlot (CraftingInput (fromIntegral n - 1)))
    | n == 5 = Just (PutInSlot (Armor Helmet))
    | n == 6 = Just (PutInSlot (Armor Chestplate))
    | n == 7 = Just (PutInSlot (Armor Leggings))
    | n == 8 = Just (PutInSlot (Armor Boots))
    | n >= 9 && n <= 35 = Just (PutInSlot (MainInventory (fromIntegral n - 9)))
    | n >= 36 && n <= 44 = PutInSlot . Hotbar <$> mkHotbarSlot (fromIntegral n - 36)
    | n == 45 = Just (PutInSlot Offhand)
    | otherwise = Nothing

toContainerSlots :: Inventory -> [Maybe ItemStack]
toContainerSlots inv =
    [ case parseCreativeSlot i of
        Just (PutInSlot slot) -> Map.lookup slot inv.slots
        _ -> Nothing
    | i <- [0 .. 45]
    ]
