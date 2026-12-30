module Packet.Types.Entity (
    EntityId (..),
    putEntityIdAsVarInt,
    getEntityIdAsVarInt,
    Hand (..),
    putHand,
    getHand,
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

data Hand = MainHand | OffHand deriving (Show)

putHand :: Hand -> Put
putHand hand = put (handVal hand)

getHand :: Get Hand
getHand =
    get @VarInt >>= \case
        VarInt 0 -> pure MainHand
        VarInt 1 -> pure OffHand
        other -> fail $ "Invalid hand " <> show other

handVal :: Hand -> VarInt
handVal MainHand = VarInt 0
handVal OffHand = VarInt 1
