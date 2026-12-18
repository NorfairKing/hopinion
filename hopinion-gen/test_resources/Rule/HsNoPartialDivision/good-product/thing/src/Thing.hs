module Thing where

import Data.Ratio ((%))
import Data.Word (Word64)

secondsToDays :: Integer -> Integer
secondsToDays s = s `div` (24 * 60 * 60)

mebibytes :: Word64 -> Word64
mebibytes w = w `div` (1024 * 1024)

nested :: Int -> Int
nested n = n `mod` ((2 * 3) * (4 * (5 :: Int)))

negatedProduct :: Int -> (Int, Int)
negatedProduct n = n `quotRem` (-(2 * 3))

hours :: Integer -> Rational
hours n = n % (60 * 60)

sixth :: Int -> Int
sixth b = b ^ (2 * 3)
