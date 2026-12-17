{-# LANGUAGE TypeApplications #-}

module Thing where

import Data.Int (Int64)
import Data.Word (Word8)

intToByte :: Int -> Word8
intToByte n = fromIntegral n

integerToInt :: Integer -> Int
integerToInt = fromIntegral

intToWord :: Int -> Word
intToWord = fromIntegral

int64ToInt :: Int64 -> Int
int64ToInt = fromIntegral

intToDouble :: Int -> Double
intToDouble = fromIntegral

literal :: Integer -> Int
literal = fromInteger

narrowed :: Double -> Float
narrowed = realToFrac

widened :: Float -> Double
widened = realToFrac

rationalToDouble :: Rational -> Double
rationalToDouble = realToFrac

written :: Int -> Word8
written = fromIntegral @Int @Word8

bytes :: [Int] -> [Word8]
bytes = map fromIntegral
