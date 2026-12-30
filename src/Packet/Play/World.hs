{-# LANGUAGE RecordWildCards #-}

module Packet.Play.World (
    SetCenterChunk (..),
    UnloadChunk (..),
    AcknowledgeBlockChange (..),
    BlockUpdate (..),
) where

import Data.Binary
import Data.Binary.Put (putInt32be)
import Optics (view)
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

newtype AcknowledgeBlockChange = AcknowledgeBlockChange VarInt

instance Send AcknowledgeBlockChange where
    type SendState AcknowledgeBlockChange = Play

    putPacket (AcknowledgeBlockChange seqId) = do
        put (VarInt 0x04)
        put seqId

data BlockUpdate = BlockUpdate
    { location :: Position
    , blockState :: BlockStateId
    }

instance Send BlockUpdate where
    type SendState BlockUpdate = Play

    putPacket BlockUpdate{..} = do
        put (VarInt 0x08)
        put location
        put (view blockStateIdVarInt blockState)
