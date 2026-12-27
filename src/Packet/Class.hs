module Packet.Class (
    Receive (..),
    Send (..),
    getFrame,
) where

import Data.Binary
import Data.Binary.Get (isolate)
import Packet.Types

-- | Packets the server can receive in state @s@.
class Receive s where
    data Incoming s
    getIncoming :: VarInt -> Get (Incoming s)

-- | A packet the server can send when in a given state.
class Send p where
    type SendState p

    -- | The packet id followed by the fields.
    putPacket :: p -> Put

-- | Read a length-prefixed packet, verifying the remaining data is of the given length
getFrame ::
    -- | Given a packet id, parse the packet body
    (VarInt -> Get a) ->
    Get a
getFrame body = do
    len <- getVarIntAsInt
    when (len < 1 || len > 0x1fffff) $ fail "bad frame length"
    isolate len (Data.Binary.get @VarInt >>= body)
