module Packet.Play.Chat (
    SystemChat (..),
) where

import Data.Binary
import Data.Binary.Put (putByteString, putWord16be)
import Data.ByteString qualified as BS
import Data.Text qualified as Text
import Packet.Class
import Packet.Play (Play)
import Packet.Types
import Witch (unsafeInto)
import Prelude hiding (get, put)

data SystemChat = SystemChat Text Bool

instance Send SystemChat where
    type SendState SystemChat = Play

    putPacket (SystemChat contents overlay) = do
        let bytes = encodeUtf8 @_ @ByteString (Text.take 16000 contents)
        put (VarInt 0x7C)
        putWord8 8
        putWord16be (unsafeInto @Word16 (BS.length bytes))
        putByteString bytes
        put overlay
