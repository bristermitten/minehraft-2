{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Packet.Types (
    VarInt (..),
    getVarInt,
    getString,
    McString,
    mcString,
    putMcString,
    Identifier,
    mkIdentifier,
    identifierText,
    identifierPath,
    GameProfile (..),
    gameProfileName,
    Username,
    BoundedText,
    boundedTextVal,
    CountedList,
    counted,
    putCounted,
    CountedMap,
    putCountedMap,
    countedMap,
    Position (..),
    BitMask (..),
    toBitMask,
    fromBitMask,
) where

import Data.Aeson (FromJSON (..), FromJSONKey (..), FromJSONKeyFunction (..), withText)
import Data.Binary
import Data.Binary.Get (getByteString, getInt64be, getWord64be)
import Data.Binary.Put (putByteString, putInt64be, putWord64be)
import Data.Bits
import Data.ByteString qualified as BS
import Data.Char (isAsciiLower, isDigit)
import Data.Map qualified as Map
import Data.Text qualified as T
import Data.UUID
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

getVarInt :: Get Int
getVarInt = do
    VarInt n <- get
    either (fail . show) pure (tryInto @Int n)

-- | A VarInt byte length followed by UTF-8.
getString :: Int -> Get Text
getString maxChars = do
    len <- getVarInt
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

-- | A namespaced name such as @minecraft:damage_type@.
data Identifier = Identifier
    { namespace :: Text
    , path :: Text
    , encoded :: McString
    -- ^ The encoded @namespace:path@. We compute this ahead of time so that 'put' becomes infallible
    }
    deriving (Eq, Ord, Show)

-- | Create an 'Identifier' from the input, using the @minecraft@ namespace as a default if not present
mkIdentifier :: Text -> Maybe Identifier
mkIdentifier text = do
    (namespace, path) <- case T.splitOn ":" text of
        [path] -> Just ("minecraft", path)
        [namespace, path] -> Just (namespace, path)
        _ -> Nothing
    guard (valid namespaceChar namespace && valid pathChar path)
    Identifier namespace path <$> mcString (namespace <> ":" <> path)
  where
    valid allowed part = not (T.null part) && T.all allowed part
    namespaceChar c = isAsciiLower c || isDigit c || c `elem` ("._-" :: String)
    pathChar c = c == '/' || namespaceChar c

identifierText :: Identifier -> Text
identifierText (Identifier namespace path _) = namespace <> ":" <> path

identifierPath :: Identifier -> Text
identifierPath (Identifier _ path _) = path

instance FromJSON Identifier where
    parseJSON = withText "identifier" parseIdentifierText

instance FromJSONKey Identifier where
    fromJSONKey = FromJSONKeyTextParser parseIdentifierText

parseIdentifierText :: (MonadFail m) => Text -> m Identifier
parseIdentifierText text = maybe (fail ("bad identifier: " <> show text)) pure (mkIdentifier text)

instance Binary Identifier where
    put (Identifier _ _ encoded) = putMcString encoded
    get = getString 32767 >>= maybe (fail "bad identifier") pure . mkIdentifier

getUUID :: Get UUID
getUUID = fromWords64 <$> getWord64be <*> getWord64be

putUUID :: UUID -> Put
putUUID uuid = do
    let (high, low) = toWords64 uuid
    putWord64be high
    putWord64be low

data GameProfile = GameProfile
    { uuid :: UUID
    , username :: Username
    , properties :: Maybe Textures
    }
    deriving (Show)

gameProfileName :: GameProfile -> Text
gameProfileName gp = decodeUtf8 (boundedTextVal gp.username)

instance Binary GameProfile where
    put (GameProfile uuid username properties) = do
        put uuid
        put username
        case properties of
            Just p -> do
                put (VarInt 1)
                put p
            Nothing -> put (VarInt 0)

    get = do
        uuid <- get
        username <- get
        texturesLen <- get @VarInt
        case texturesLen of
            VarInt 0 -> pure (GameProfile uuid username Nothing)
            _ -> do
                GameProfile uuid username . Just <$> get @Textures

data Textures = Textures
    { value :: BoundedText 32767
    , signature :: Maybe (BoundedText 1024)
    }
    deriving (Show)

instance Binary Textures where
    put (Textures val sig) = do
        put val
        put sig
    get = Textures <$> get <*> get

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
data CountedList a = CountedList VarInt [a]

-- | Create a 'CountedList' or fail if the length would be too long
counted :: [a] -> Maybe (CountedList a)
counted items = do
    count <- rightToMaybe (tryInto @Int32 (length items))
    pure (CountedList (VarInt count) items)

putCounted :: (a -> Put) -> CountedList a -> Put
putCounted putItem (CountedList count items) = put count *> traverse_ putItem items

-- | A map-like structure, internally represented as a 'CountedList' of keys and values
newtype CountedMap k a = CountedMap (CountedList (k, a))

countedMap :: (a -> Maybe b) -> Map k a -> Maybe (CountedMap k b)
countedMap f = fmap CountedMap . counted <=< traverse (\(name, value) -> (name,) <$> f value) . Map.toList

putCountedMap :: (Binary k) => (a -> Put) -> CountedMap k a -> Put
putCountedMap putValue (CountedMap m) = putCounted (\(name, value) -> put name *> putValue value) m

data Position = Position
    { x :: Int
    , y :: Int
    , z :: Int
    }

encodePosition :: Position -> Int64
encodePosition (Position{..}) =
    -- ((x & 0x3FFFFFF) << 38) | ((z & 0x3FFFFFF) << 12) | (y & 0xFFF)
    ((into @Int64 x .&. 0x3FFFFFF) `shift` 38) .|. ((into @Int64 z .&. 0x3FFFFFF) `shift` 12) .|. (into @Int64 y .&. 0xFFF)

decodePosition :: Int64 -> Position
decodePosition val =
    let x = unsafeInto @Int (val `shiftR` 38)
        y = unsafeInto @Int ((val `shiftL` 52) `shiftR` 52)
        z = unsafeInto @Int ((val `shiftL` 26) `shiftR` 38)
     in Position{..}

instance Binary Position where
    put = put . encodePosition
    get = decodePosition <$> get

class (Enum a, Bounded a) => BitMask a where
    type MaskSize a :: Type
    type MaskSize a = Word8
    maskId :: a -> MaskSize a

toBitMask :: (BitMask a, Bits (MaskSize a), Num (MaskSize a)) => [a] -> MaskSize a
toBitMask = foldl' (\acc v -> acc .|. maskId v) 0

fromBitMask :: forall a. (BitMask a, Bits (MaskSize a), Num (MaskSize a)) => MaskSize a -> [a]
fromBitMask word =
    foldl' (\acc a -> if (word .&. maskId a) /= 0 then a : acc else acc) [] [minBound @a .. maxBound]
