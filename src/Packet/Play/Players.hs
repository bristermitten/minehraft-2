module Packet.Play.Players (
    PlayerInfoUpdate (..),
    PlayerInfoRemove (..),
) where

import Data.Binary
import Data.UUID (UUID)
import Packet.Class
import Packet.Play (Play)
import Packet.Types
import Prelude hiding (get, put)

newtype PlayerInfoUpdate = AddPlayers [GameProfile]

instance Send PlayerInfoUpdate where
    type SendState PlayerInfoUpdate = Play

    putPacket (AddPlayers profiles) = do
        put (VarInt 0x47)
        putWord8 0x1 -- TODO REVISIT
        putLengthedList (\profile -> put profile.uuid *> put profile.username *> putProperties profile) profiles

newtype PlayerInfoRemove = PlayerInfoRemove [UUID]

instance Send PlayerInfoRemove where
    type SendState PlayerInfoRemove = Play

    putPacket (PlayerInfoRemove uuids) = do
        put (VarInt 0x46)
        putLengthedList put uuids
