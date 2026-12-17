module Thing where

import Data.Fixed (divMod', mod')
import Data.Ratio ((%))
import Numeric.Natural (Natural)

-- Division at Double gives Infinity rather than throwing.
ratio :: Double -> Double -> Double
ratio a b = a / b

inverse :: Double -> Double
inverse = recip

-- The caller hands over the instance, which need not be Ratio's.
mean :: (Fractional a) => a -> a -> a
mean total n = total / n

half :: Rational -> Rational
half r = r / 2

tenfold :: Rational -> Rational
tenfold r = r / 0.1

negatedHalf :: Rational -> Rational
negatedHalf r = r / (-2)

inverseOfTwo :: Rational
inverseOfTwo = recip 2

third :: Integer -> Rational
third n = n % 3

negated :: Integer -> Rational
negated n = n % (-1)

squared :: Int -> Int
squared n = n ^ 2

one :: Int -> Int
one n = n ^ (0 :: Int)

-- An unsigned exponent cannot be negative.
naturalPower :: Int -> Natural -> Int
naturalPower b e = b ^ e

wordPower :: Int -> Word -> Int
wordPower b e = b ^ e

fractionalPower :: Double -> Int -> Double
fractionalPower b e = b ^^ e

degrees :: Double -> Double
degrees a = a `mod'` 360

fraction :: Double -> Double
fraction a = mod' a 0.5

halves :: Double -> (Integer, Double)
halves a = divMod' a 0.5
