{-# LANGUAGE NumericUnderscores #-}

module Thing where

import Data.Int (Int64)
import Data.Word (Word64)
import Thing.Limits (payloadSizeLimit)
import qualified Thing.Limits as Limits

nanosPerSecond :: Int64
nanosPerSecond = 1_000_000_000

seconds :: Int64 -> Int64
seconds nanos = nanos `div` nanosPerSecond

newtype Size = Size Word64

formatBytesHuman :: Size -> String
formatBytesHuman (Size w)
  | w < mib = unwords [show (w `div` kib), "KiB"]
  | w < gib = unwords [show (w `div` mib), "MiB"]
  | otherwise = unwords [show (w `div` gib), "GiB"]
  where
    kib = 1024
    mib = kib * 1024
    gib = mib * 1024

chunks :: IO Int
chunks = do
  let chunkSize = 1024
  pure (payloadSizeLimit `div` chunkSize)

payloads :: Int -> Int
payloads n = n `div` payloadSizeLimit

qualifiedPayloads :: Int -> Int
qualifiedPayloads n = div n Limits.payloadSizeLimit

-- The inner binding is the divisor, and it is not 0.
shadowed :: Int -> Int
shadowed n =
  let zero = 1
   in n `mod` zero
  where
    zero = 0
