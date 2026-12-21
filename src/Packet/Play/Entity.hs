{-# LANGUAGE RecordWildCards #-}

module Packet.Play.Entity (
    SpawnEntity (..),
    RemoveEntities (..),
    SetEntityMetadata (..),
) where

import Data.Binary
import Data.Binary.Put (putDoublebe)
import Data.UUID (UUID)
import Packet.Class
import Packet.Play (Play)
import Packet.Play.Metadata (EntityMetadata (..), putMetaEntry)
import Packet.Types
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
