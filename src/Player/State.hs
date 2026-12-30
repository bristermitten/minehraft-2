{-# LANGUAGE RecordWildCards #-}

module Player.State where

import Inventory
import Packet (EntityFlag (..), EntityMetadata (..), MetaEntry (..), MetaKey (..), Pose (..))
import Packet.Play (PlayerInputType (..))
import qualified Data.Map as Map
import Item

data PlayerState = PlayerState
    { inputFlags :: [PlayerInputType]
    , inventory :: Inventory
    }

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
data Appearance = Appearance {flags :: [EntityFlag], pose :: Pose} deriving (Eq)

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
    deriving (Eq, Show)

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
