module Packet.Types.Wire (
    VarInt (..),
    getVarIntAsInt,
    getString,
    McString,
    mcString,
    putMcString,
    BoundedText,
    Username,
    boundedTextVal,
    CountedList,
    counted,
    putCounted,
    CountedMap,
    countedMap,
    putCountedMap,
    putLengthedList,
) where

import Data.Binary
import Data.Binary.Get (getByteString, getWord64be)
import Data.Binary.Put (putByteString, putWord64be)
import Data.Bits
import Data.ByteString qualified as BS
import Data.Map qualified as Map
import Data.Text qualified as T
import Data.UUID (UUID, fromWords64, toWords64)
import Witch (into, tryInto, unsafeInto)
import Prelude hiding (get, put)

newtype VarInt = VarInt Int32
    deriving (Eq, Ord, Show)

instance Binary VarInt where
    get = VarInt <$> go 0
      where
        go :: Int -> Get Int32
        go shift = do
            when (shift > 28) $ fail "VarInt longer than 5 bytes"
            b <- getWord8
            let low = into @Int32 (b .&. 0x7f) `shiftL` shift
            if testBit b 7 then (low .|.) <$> go (shift + 7) else pure low

    put (VarInt n)
        | n .&. complement 0x7f == 0 = putWord8 (low7 n)
        | otherwise = do
            putWord8 (low7 n `setBit` 7)
            -- turn the arithmetic shift into a logical one
            put (VarInt ((n `shiftR` 7) .&. 0x01ffffff))

-- | The low seven bits as a byte
low7 :: Int32 -> Word8
low7 n = foldl' setBit zeroBits (filter (testBit n) [0 .. 6])

getVarIntAsInt :: Get Int
getVarIntAsInt = do
    VarInt n <- get @VarInt
    either (fail . show) pure (tryInto @Int n)

-- | A VarInt byte length followed by UTF-8.
getString :: Int -> Get Text
getString maxChars = do
    len <- getVarIntAsInt
    when (len < 0 || len > maxChars * 3) $ fail ("bad string length, expected " <> show maxChars <> ", but was " <> show len)
    getByteString len >>= either (fail . show) pure . decodeUtf8Strict

data McString
    = McString
        -- | Length of the string
        VarInt
        -- | String data encoded in the minecraft format (just UTF-8)
        ByteString
    deriving (Eq, Ord, Show)

mcString :: Text -> Maybe McString
mcString text = do
    guard (T.length text <= 32767)
    let bytes = encodeUtf8 text
    len <- rightToMaybe (tryInto @Int32 (BS.length bytes))
    pure (McString (VarInt len) bytes)

putMcString :: McString -> Put
putMcString (McString len bytes) = put len >> putByteString bytes

getUUID :: Get UUID
getUUID = fromWords64 <$> getWord64be <*> getWord64be

putUUID :: UUID -> Put
putUUID uuid = do
    let (high, low) = toWords64 uuid
    putWord64be high
    putWord64be low

type Username = BoundedText 16

data BoundedText (n :: Nat) = BoundedText VarInt ByteString
    deriving (Show)

boundedTextVal :: BoundedText n -> ByteString
boundedTextVal (BoundedText _ v) = v

mkBounded :: forall n. (KnownNat n) => Text -> Maybe (BoundedText n)
mkBounded text = do
    chars <- rightToMaybe (tryInto @Natural (T.length text))
    guard (chars <= natVal (Proxy @n))
    let bytes = encodeUtf8 text
    len <- rightToMaybe (tryInto @Int32 (BS.length bytes))
    pure (BoundedText (VarInt len) bytes)

instance (KnownNat n) => Binary (BoundedText n) where
    put (BoundedText len bytes) = put len >> putByteString bytes
    get = do
        limit <- either (fail . show) pure (tryInto @Int (natVal (Proxy @n)))
        text <- getString limit
        maybe (fail "string too long") pure (mkBounded text)

{- | A list with its length, a "Prefixed Array" in the protocol terminology.
You can assume that the length will fit inside a 'VarInt'.
-}
data CountedList a = CountedList VarInt [a] deriving (Show)

-- | Create a 'CountedList' or fail if the length would be too long
counted :: [a] -> Maybe (CountedList a)
counted items = do
    count <- rightToMaybe (tryInto @Int32 (length items))
    pure (CountedList (VarInt count) items)

putCounted :: (a -> Put) -> CountedList a -> Put
putCounted putItem (CountedList count items) = put count *> traverse_ putItem items

-- | A map-like structure, internally represented as a 'CountedList' of keys and values
newtype CountedMap k a = CountedMap (CountedList (k, a)) deriving (Show)

countedMap :: (a -> Maybe b) -> Map k a -> Maybe (CountedMap k b)
countedMap f =
    fmap CountedMap
        . counted
        <=< traverse (\(name, value) -> (name,) <$> f value)
        . Map.toList

putCountedMap :: (Binary k) => (a -> Put) -> CountedMap k a -> Put
putCountedMap putValue (CountedMap m) = putCounted (\(name, value) -> put name *> putValue value) m

putLengthedList :: (a -> Put) -> [a] -> Put
putLengthedList putItem items = do
    put (VarInt (unsafeInto @Int32 (length items)))
    traverse_ putItem items
