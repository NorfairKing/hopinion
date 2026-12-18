module Thing where

import Data.Int (Int8)
import Data.Ratio (Ratio, (%))
import Data.Word (Word32)

-- 65536 * 65536 is 0 at Word32.
wrapsToZero :: Word32 -> Word32
wrapsToZero w = w `div` (65536 * 65536)

-- 17 * 15 is -1 at Int8.
wrapsToMinusOne :: Int8 -> Int8
wrapsToMinusOne n = n `quot` (17 * 15)

-- 65536 * 65536 is 0 where Int has 32 bits.
zeroOnSomePlatforms :: Int -> Int
zeroOnSomePlatforms n = n `rem` (65536 * 65536)

zero :: Integer -> Integer
zero n = n `mod` (0 * 5)

ratioByZero :: Integer -> Rational
ratioByZero n = n % (0 * 7)

negativePower :: Int -> Int
negativePower b = b ^ (2 * (-3))

-- The caller hands over the instance, whose multiplication can give 0.
anyType :: (Integral a) => a -> a
anyType n = n `div` (24 * 60 * 60)

zeroFactor :: Rational -> Rational
zeroFactor r = r / (0.0 * 30.42)

zeroInverse :: Rational
zeroInverse = recip (0 * 0.5)

-- Ratio Int wraps, so a product there is judged as an expression.
boundedRatio :: Ratio Int -> Ratio Int
boundedRatio r = r / (0.5 * 2)
