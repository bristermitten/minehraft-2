{-# LANGUAGE RecordWildCards #-}

module Packet.Play.Entity (
    SpawnEntity (..),
    RemoveEntities (..),
    SetEntityMetadata (..),
    EquipmentSlot (..),
    SetEquipment (..),
    SetContainerContent (..),
    WindowId (..),
    SetHeldSlot (..),
) where

import Data.Binary (Binary (put), Put, putWord8)
import Data.Binary.Put (putDoublebe)
import Data.Bits ((.|.))
import Data.UUID (UUID)
import Inventory (ArmorSlot (..), HotbarSlot (..))
import Item (ItemStack, putSlot)
import Packet.Class (Send (..))
import Packet.Play (Play)
import Packet.Play.Metadata (EntityMetadata (..), putMetaEntry)
import Packet.Play.Movement (Hand (..))
import Packet.Types (
    Angle,
    EntityId (..),
    LpVec3,
    VarInt (..),
    putAngle,
    putEntityIdAsVarInt,
    putLengthedList,
    putLpVec3,
 )
import Prelude hiding (get, put)

data SpawnEntity = SpawnEntity
    { entityId :: VarInt
    , entityUUID :: UUID
    , entityType :: VarInt
    , x :: Double
    , y :: Double
    , z :: Double
    , velocity :: LpVec3
    , pitch :: Angle
    , yaw :: Angle
    , headYaw :: Angle
    , entityData :: Maybe VarInt -- todo tidy
    }

instance Send SpawnEntity where
    type SendState SpawnEntity = Play

    putPacket (SpawnEntity{..}) = do
        put (VarInt 0x1)
        put entityId
        put entityUUID
        put entityType
        putDoublebe x
        putDoublebe y
        putDoublebe z
        putLpVec3 velocity
        putAngle pitch
        putAngle yaw
        putAngle headYaw
        maybe (put (VarInt 0)) put entityData

newtype RemoveEntities
    = RemoveEntities
        [EntityId]

instance Send RemoveEntities where
    type SendState RemoveEntities = Play

    putPacket (RemoveEntities entities) = do
        put (VarInt 0x4E)
        putLengthedList (\(EntityId id') -> put (VarInt id')) entities

data SetEntityMetadata = SetEntityMetadata
    { entity :: EntityId
    , metadata :: EntityMetadata
    }

instance Send SetEntityMetadata where
    type SendState SetEntityMetadata = Play

    putPacket (SetEntityMetadata{metadata = EntityMetadata entries, ..}) = do
        put (VarInt 0x65)
        putEntityIdAsVarInt entity

        for_ entries putMetaEntry

        putWord8 0xff -- end of array

data SetEquipment = SetEquipment
    { entityId :: EntityId
    , equipment :: NonEmpty (EquipmentSlot, Maybe ItemStack)
    }

data EquipmentSlot
    = EquipHand Hand
    | EquipArmor ArmorSlot

equipmentSlotId :: EquipmentSlot -> Word8
equipmentSlotId (EquipHand MainHand) = 0
equipmentSlotId (EquipHand OffHand) = 1
equipmentSlotId (EquipArmor Boots) = 2
equipmentSlotId (EquipArmor Leggings) = 3
equipmentSlotId (EquipArmor Chestplate) = 4
equipmentSlotId (EquipArmor Helmet) = 5

putEquipmentSlot :: EquipmentSlot -> Put
putEquipmentSlot = putWord8 . equipmentSlotId

instance Send SetEquipment where
    type SendState SetEquipment = Play

    putPacket (SetEquipment{..}) = do
        put (VarInt 0x68)
        putEntityIdAsVarInt entityId

        putEquipments equipment
      where
        putEquipments ((eSlot, slot) :| []) = do
            putEquipmentSlot eSlot
            putSlot slot
        putEquipments ((eSlot, slot) :| (restH : restT)) = do
            putWord8 (equipmentSlotId eSlot .|. 0x80)
            putSlot slot
            putEquipments (restH :| restT)

data SetContainerContent = SetContainerContent
    { windowId :: WindowId
    , stateId :: VarInt
    , slotData :: [Maybe ItemStack]
    , carriedItem :: Maybe ItemStack
    }

data WindowId = PlayerInventoryWindow | OtherWindowId VarInt

windowIdVal :: WindowId -> VarInt
windowIdVal PlayerInventoryWindow = VarInt 0
windowIdVal (OtherWindowId other) = other

instance Send SetContainerContent where
    type SendState SetContainerContent = Play

    putPacket SetContainerContent{..} = do
        put (VarInt 0x12)

        put (windowIdVal windowId)
        put stateId
        putLengthedList putSlot slotData
        putSlot carriedItem

newtype SetHeldSlot = SetHeldSlot HotbarSlot

instance Send SetHeldSlot where
    type SendState SetHeldSlot = Play

    putPacket (SetHeldSlot (HotbarSlot idx)) = do
        put (VarInt 0x6B)
        put (VarInt (fromIntegral idx))
