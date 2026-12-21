module Packet.Types.Entity (
    EntityId (..),
    putEntityIdAsVarInt,
    getEntityIdAsVarInt
) where

import Data.Binary
import Data.Binary.Get (getInt32be)
import Data.Binary.Put (putInt32be)
import Packet.Types.Wire (VarInt (..))
import Prelude hiding (get, put)

newtype EntityId = EntityId Int32 deriving (Show, Eq, Ord)

putEntityIdAsVarInt :: EntityId -> Put
putEntityIdAsVarInt (EntityId id) = put (VarInt id)

getEntityIdAsVarInt :: Get EntityId
getEntityIdAsVarInt = fmap (\(VarInt v) -> EntityId v) (get @VarInt)

instance Binary EntityId where
    put (EntityId i) = putInt32be i
    get = EntityId <$> getInt32be
