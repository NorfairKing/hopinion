module Thing where

import Data.Word (Word8)

lowByte :: Int -> Word8
lowByte n =
  -- [allow:HsNoNarrowingConversion] Spelled out to show that a suppression covers one declaration.
  fromIntegral n

intToByte :: Int -> Word8
intToByte = fromIntegral
