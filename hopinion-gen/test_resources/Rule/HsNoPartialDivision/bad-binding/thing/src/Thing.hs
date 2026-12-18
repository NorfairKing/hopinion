module Thing where

import Data.Word (Word32)
import Thing.Limits (noLimit)

zero :: Int
zero = 0

byZero :: Int -> Int
byZero n = n `div` zero

-- 65536 * 65536 is 0 at Word32.
byWrapped :: Word32 -> Word32
byWrapped w = w `div` wrapped
  where
    wrapped = 65536 * 65536

-- The inner binding is the divisor, and it is 0.
shadowed :: Int -> Int
shadowed n =
  let size = 0
   in n `div` size
  where
    size = 1024

imported :: Int -> Int
imported n = n `rem` noLimit

-- Bindings that refer to each other have no value.
cyclic :: Int -> Int
cyclic n = n `div` a
  where
    a = b * 2
    b = a * 2

-- An argument has no value the rule can know.
argument :: Int -> Int -> Int
argument n d = n `div` k
  where
    k = d * 2
