{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RequiredTypeArguments #-}

module Packet.Types.Spatial (
    Position (..),
    LpVec3 (..),
    putLpVec3,
    Angle (..),
    putAngle,
    toAngle,
) where

import Data.Binary
import Data.Binary.Put (putWord32be)
import Data.Bits
import Data.List (maximum)
import Packet.Types.BitMask (lowBits)
import Packet.Types.Wire (VarInt (..))
import Witch (into, tryInto, unsafeInto)
import Prelude hiding (get, put)

data Position = Position
    { x :: Int
    , y :: Int
    , z :: Int
    }
    deriving stock (Show)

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

data LpVec3 = LpVec3 Double Double Double

lpVec3_MAX_QUANTIZED_VALUE :: Double
lpVec3_MAX_QUANTIZED_VALUE = 32766.0

lpVec3_SCALE_BITS :: Int64
lpVec3_SCALE_BITS = 0x03

lpVec3_CONTINUATION_FLAG :: Int64
lpVec3_CONTINUATION_FLAG = 0x04

packLpVec3Elem :: Double -> Int64
packLpVec3Elem value =
    floor (((value * 0.5 + 0.5) * lpVec3_MAX_QUANTIZED_VALUE) + 0.5)

putLpVec3 :: LpVec3 -> Put
putLpVec3 (LpVec3 x y z) = do
    let maxCoordinate = maximum [abs x, abs y, abs z]

    if any isNaN [x, y, z] || maxCoordinate < 1.0 / lpVec3_MAX_QUANTIZED_VALUE
        then
            putWord8 0
        else do
            let scaleFactor = ceiling @_ @Int64 maxCoordinate
            case tryInto @Double scaleFactor of
                Left _ -> putWord8 0
                Right scale -> do
                    let needContinuation = (scaleFactor .&. lpVec3_SCALE_BITS) /= scaleFactor
                    let packedScale = if needContinuation then scaleFactor .&. lpVec3_SCALE_BITS .|. lpVec3_CONTINUATION_FLAG else scaleFactor
                    let packedX = packLpVec3Elem (x / scale) `shiftL` 3
                    let packedY = packLpVec3Elem (y / scale) `shiftL` 18
                    let packedZ = packLpVec3Elem (z / scale) `shiftL` 33

                    let packed = packedZ .|. packedY .|. packedX .|. packedScale
                    putWord8 (lowBits Word8 packed)
                    putWord8 (lowBits Word8 (packed `shiftR` 8))
                    putWord32be (lowBits Word32 (packed `shiftR` 16))
                    when needContinuation $
                        put (VarInt (lowBits Int32 scaleFactor `shiftR` 2))

newtype Angle = Angle Word8

toAngle :: Float -> Angle
toAngle degrees = Angle (lowBits @Int32 Word8 (floor (degrees * 256 / 360)))

putAngle :: Angle -> Put
putAngle (Angle turns) = putWord8 turns
