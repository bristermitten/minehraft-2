{-# LANGUAGE RecordWildCards #-}

module Packet.Play.World (
    SetCenterChunk (..),
    UnloadChunk (..),
) where

import Data.Binary
import Data.Binary.Put (putInt32be)
import Packet.Class
import Packet.Play (Play)
import Packet.Types
import World
import Prelude hiding (get, put)

newtype SetCenterChunk = SetCenterChunk ChunkPos

instance Send SetCenterChunk where
    type SendState SetCenterChunk = Play

    putPacket (SetCenterChunk (ChunkPos{..})) = do
        put (VarInt 0x60)
        put (VarInt x)
        put (VarInt z)

newtype UnloadChunk = UnloadChunk ChunkPos

instance Send UnloadChunk where
    type SendState UnloadChunk = Play

    putPacket (UnloadChunk (ChunkPos{..})) = do
        put (VarInt 0x26)
        putInt32be z
        putInt32be x
