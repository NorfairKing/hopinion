module Thing where

import Data.Word (Word8)

-- Nothing names the types.
withoutSignature :: [Int] -> [Word8]
withoutSignature = map narrow
  where
    narrow = fromIntegral

polymorphic :: (Integral a) => a -> Word8
polymorphic = fromIntegral

constrained :: (Num b) => Int -> b
constrained = fromIntegral

plusOne :: Int -> Word8
plusOne n = fromIntegral n + 1

clamped :: Int -> Word8
clamped n = fromIntegral (max 0 (min 255 n))

twoEquations :: Int -> Word8
twoEquations 0 = 0
twoEquations n = fromIntegral n

guarded :: Int -> Word8
guarded n
  | n > 0 = fromIntegral n
  | otherwise = 0

inline :: [Int] -> [Word8]
inline = map fromIntegral

class ToByte a where
  toByte :: a -> Word8

-- The signature is the class's, which is polymorphic.
instance ToByte Int where
  toByte = fromIntegral
