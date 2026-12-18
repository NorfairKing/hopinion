module Thing where

import Data.Word (Word8)

lowBytes :: [Int] -> [Word8]
lowBytes ns =
  -- [allow:HsNoNarrowingConversion] Spelled out to show that a suppression covers one declaration.
  map fromIntegral ns

intsToBytes :: [Int] -> [Word8]
intsToBytes = map fromIntegral
