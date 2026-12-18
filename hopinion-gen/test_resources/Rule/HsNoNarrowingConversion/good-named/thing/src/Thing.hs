{-# LANGUAGE TypeApplications #-}

module Thing where

import Data.Int (Int64)
import Data.Word (Word32, Word8)

-- The name and the signature say what is lost, and every use goes through it.
int64ToInt :: Int64 -> Int
int64ToInt = fromIntegral

intToWord8 :: Int -> Word8
intToWord8 n = fromIntegral n

intToWord8Written :: Int -> Word8
intToWord8Written = fromIntegral @Int @Word8

doubleToFloat :: Double -> Float
doubleToFloat = realToFrac

rationalToDouble :: Rational -> Double
rationalToDouble = realToFrac

integerToWord8 :: Integer -> Word8
integerToWord8 = fromInteger

rationalToFloat :: Rational -> Float
rationalToFloat = fromRational

type Count = Int

countToWord8 :: Count -> Word8
countToWord8 = fromIntegral

total :: [Int] -> Word32
total =
  let intToWord32 :: Int -> Word32
      intToWord32 = fromIntegral
   in sum . map intToWord32

totalWhere :: [Int] -> Word32
totalWhere = sum . map intToWord32
  where
    intToWord32 :: Int -> Word32
    intToWord32 n = fromIntegral n
