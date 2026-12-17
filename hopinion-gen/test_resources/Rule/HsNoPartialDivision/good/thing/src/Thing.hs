{-# LANGUAGE TypeApplications #-}

module Thing where

import Data.Bits ((.&.))
import Data.Function ((&))
import Numeric.Natural (Natural)

-- Prefix, with the divisor as the second argument.
minutes :: Int -> Int
minutes seconds = div seconds 60

-- Infix.
hours :: Int -> Int
hours seconds = seconds `quot` 3600

-- Infix, followed by an operator that binds no tighter.
halfPlusOne :: Int -> Int
halfPlusOne n = n `div` 2 + 1

-- A right section.
evens :: [Int] -> [Int]
evens = filter ((== 0) . (`mod` 2))

-- Parenthesised, with a type signature.
digits :: Int -> (Int, Int)
digits n = n `divMod` (10 :: Int)

-- A negative literal other than -1.
flipped :: Int -> Int
flipped n = rem n (-7)

-- A type application on the function.
pairs :: Int -> (Int, Int)
pairs n = quotRem @Int n 2

-- The divisor of the parenthesised use is its own.
power :: Int -> Natural -> Int
power n e = (n `div` 2) ^ e

-- The function in parentheses, applied prefix.
parenthesised :: Int -> Int
parenthesised n = (div) n 4

-- Two divisions in a chain.
quartered :: Int -> Int
quartered n = n `div` 2 `div` 3

-- An operator as tight as ^, over the result of divMod.
infixr 8 ^^^

(^^^) :: (Int, Int) -> Int -> (Int, Int)
(q, r) ^^^ e = (q * e, r)

-- divMod has no fixity declaration, so it binds tighter than ^^^, and its divisor is 2.
powered :: Int -> Int -> (Int, Int)
powered n e = n `divMod` 2 ^^^ e

-- Operators that bind no tighter than division.
isOdd :: Int -> Bool
isOdd n = n `mod` 2 .&. 1 == 1

shown :: Int -> String
shown n = n `div` 2 & show

-- The function applied to its first argument in parentheses.
grouped :: Int -> Int
grouped n = (div n) 8
