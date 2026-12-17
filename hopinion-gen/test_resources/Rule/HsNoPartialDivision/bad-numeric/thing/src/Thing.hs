module Thing where

import Data.Fixed (div', divMod', mod')
import Data.Ratio (Ratio, (%))

share :: Integer -> Integer -> Rational
share n d = n % d

ratioByZero :: Integer -> Rational
ratioByZero n = n % 0

perPerson :: Rational -> Rational -> Rational
perPerson total people = total / people

prefixDivide :: Rational -> Rational -> Rational
prefixDivide total people = (/) total people

byZeroSection :: Rational -> Rational
byZeroSection = (/ 0)

smallRatio :: Ratio Int -> Ratio Int -> Ratio Int
smallRatio a b = a / b

anyRatio :: (Integral a) => Ratio a -> Ratio a -> Ratio a
anyRatio a b = a / b

inverse :: Rational -> Rational
inverse = recip

inverseOf :: Rational -> Rational
inverseOf r = recip r

inverseOfZero :: Rational
inverseOfZero = recip 0

power :: Int -> Int -> Int
power b e = b ^ e

bigPower :: Integer -> Integer -> Integer
bigPower b e = (^) b e

inverted :: Int -> Int
inverted b = b ^ (-1)

negativePower :: Double -> Double
negativePower b = b ^ (-2)

turns :: Double -> Double -> Integer
turns angle period = angle `div'` period

wrapped :: Double -> Double -> Double
wrapped angle period = mod' angle period

split :: Double -> Double -> (Integer, Double)
split angle period = angle `divMod'` period

fixedByZero :: Double -> Double
fixedByZero x = x `mod'` 0
