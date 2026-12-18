{-# LANGUAGE TypeApplications #-}

module Thing where

import Data.Int (Int64)
import Data.Word (Word8)

intsToBytes :: [Int] -> [Word8]
intsToBytes ns = map (\n -> fromIntegral n) ns

integersToInts :: [Integer] -> [Int]
integersToInts = map fromIntegral

intsToWords :: [Int] -> [Word]
intsToWords = map fromIntegral

int64sToInts :: [Int64] -> [Int]
int64sToInts = map fromIntegral

intsToDoubles :: [Int] -> [Double]
intsToDoubles = map fromIntegral

literals :: [Integer] -> [Int]
literals = map fromInteger

narrowed :: [Double] -> [Float]
narrowed = map realToFrac

widened :: [Float] -> [Double]
widened = map realToFrac

rationalsToDoubles :: [Rational] -> [Double]
rationalsToDoubles = map realToFrac

written :: [Int] -> [Word8]
written = map (fromIntegral @Int @Word8)

bytes :: [Int] -> [Word8]
bytes = map fromIntegral
