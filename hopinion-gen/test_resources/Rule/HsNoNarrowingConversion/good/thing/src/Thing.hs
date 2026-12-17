{-# LANGUAGE TypeApplications #-}

module Thing where

import Data.Int (Int32, Int64)
import Data.Word (Word16, Word8)
import Numeric.Natural (Natural)

byteToInt :: Word8 -> Int
byteToInt = fromIntegral

intToInteger :: Int -> Integer
intToInteger n = fromIntegral n

intToInt64 :: Int -> Int64
intToInt64 = fromIntegral

int32ToInt :: Int32 -> Int
int32ToInt = fromIntegral

int32ToDouble :: Int32 -> Double
int32ToDouble = realToFrac

shortToFloat :: Word16 -> Float
shortToFloat = fromIntegral

wordToNatural :: Word -> Natural
wordToNatural = fromIntegral

naturalToInteger :: Natural -> Integer
naturalToInteger = fromIntegral

intToRational :: Int -> Rational
intToRational = fromIntegral

integerToRational :: Integer -> Rational
integerToRational = fromInteger

sameInt :: Int -> Int
sameInt = fromIntegral

written :: [Word8] -> [Int]
written = map (fromIntegral @Word8 @Int)

-- A function of the module's own, by the same name, is not base's.
fromIntegral' :: ()
fromIntegral' = ()
