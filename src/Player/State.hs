{-# LANGUAGE RecordWildCards #-}

module Player.State where

import Data.Map qualified as Map
import Inventory
import Item
import Packet (EntityFlag (..), EntityMetadata (..), EquipmentSlot (..), Hand (..), MetaEntry (..), MetaKey (..), Pose (..))
import Packet.Play (PlayerInputType (..))

data PlayerState = PlayerState
    { inputFlags :: [PlayerInputType]
    , position :: PlayerPosition
    , inventory :: Inventory
    }
    deriving stock  (Show)

data PlayerPosition = PlayerPosition
    { x :: Double
    , y :: Double
    , z :: Double
    , yaw :: Float
    , headYaw :: Float
    , pitch :: Float
    }
    deriving stock  (Eq, Show, Generic)

setSlot :: InventorySlot -> Maybe ItemStack -> Inventory -> Inventory
setSlot slot stack inv =
    inv{slots = Map.alter (const stack) slot inv.slots}

selectHotbar :: HotbarSlot -> Inventory -> Inventory
selectHotbar slot inv = inv{selectedSlot = slot}

isSneaking :: PlayerState -> Bool
isSneaking playerState = InputSneak `elem` playerState.inputFlags

applyInput :: [PlayerInputType] -> PlayerState -> PlayerState
applyInput inputs playerState = playerState{inputFlags = inputs}

-- | The public output of how a player appears to other players, derived from its internal state
data Appearance = Appearance {flags :: [EntityFlag], pose :: Pose} deriving stock (Eq)

appearance :: PlayerState -> Appearance
appearance playerState =
    let (sneakFlags, pose) = if isSneaking playerState then ([PressingSneakKey], Sneaking) else ([], Standing)
        sprintFlags = [Sprinting | InputSprint `elem` playerState.inputFlags]
     in Appearance (sneakFlags <> sprintFlags) pose

appearanceToMetadata :: Appearance -> EntityMetadata
appearanceToMetadata Appearance{..} =
    EntityMetadata
        [ SharedFlags := flags
        , PoseKey := pose
        ]

-- Public equipment view for the SetEquipment packet
data Equipment = Equipment
    { mainHand :: Maybe ItemStack
    , offHand :: Maybe ItemStack
    , helmet :: Maybe ItemStack
    , chestplate :: Maybe ItemStack
    , leggings :: Maybe ItemStack
    , boots :: Maybe ItemStack
    }
    deriving stock (Eq, Show)

equipment :: PlayerState -> Equipment
equipment st =
    Equipment
        { mainHand = heldItem st.inventory
        , offHand = slot Offhand
        , helmet = slot (Armor Helmet)
        , chestplate = slot (Armor Chestplate)
        , leggings = slot (Armor Leggings)
        , boots = slot (Armor Boots)
        }
  where
    slot s = Map.lookup s st.inventory.slots

equipmentSlots :: Equipment -> [(EquipmentSlot, Maybe ItemStack)]
equipmentSlots eq =
    [ (EquipHand MainHand, eq.mainHand)
    , (EquipHand OffHand, eq.offHand)
    , (EquipArmor Boots, eq.boots)
    , (EquipArmor Leggings, eq.leggings)
    , (EquipArmor Chestplate, eq.chestplate)
    , (EquipArmor Helmet, eq.helmet)
    ]

diffEquipment :: Equipment -> Equipment -> [(EquipmentSlot, Maybe ItemStack)]
diffEquipment old new =
    [ (slot, newItem)
    | ((slot, oldItem), (_, newItem)) <- zip (equipmentSlots old) (equipmentSlots new)
    , oldItem /= newItem
    ]

occupiedEquipment :: Equipment -> [(EquipmentSlot, Maybe ItemStack)]
occupiedEquipment = filter (isJust . snd) . equipmentSlots
