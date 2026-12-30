{-# LANGUAGE RequiredTypeArguments #-}

module Packet.Types.BitMask (
    BitMask (..),
    toBitMask,
    fromBitMask,
    lowBits,
) where

import Data.Bits

class (Enum a, Bounded a) => BitMask a where
    type MaskSize a :: Type
    type MaskSize _a = Word8
    maskId :: a -> MaskSize a

toBitMask :: (BitMask a, Bits (MaskSize a), Num (MaskSize a)) => [a] -> MaskSize a
toBitMask = foldl' (\acc v -> acc .|. maskId v) 0

fromBitMask :: forall a. (BitMask a, Bits (MaskSize a), Num (MaskSize a)) => MaskSize a -> [a]
fromBitMask word =
    foldl' (\acc a -> if (word .&. maskId a) /= 0 then a : acc else acc) [] [minBound @a .. maxBound]

{- | like a cast to a smaller type in Java, truncating to a smaller type
>>> lowBits Word8 65566
30
>>> lowBits Word8 (-1)
255
-}
lowBits :: forall a -> (FiniteBits a, Bits i) => i -> a
lowBits a val =
    let bitSizeOfA = finiteBitSize @a emptyTarget
        emptyTarget = zeroBits @a
     in foldl' setBit emptyTarget (filter (testBit val) [0 .. bitSizeOfA])
