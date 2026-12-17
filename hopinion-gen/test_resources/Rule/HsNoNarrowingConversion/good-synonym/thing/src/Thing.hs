module Thing where

import Data.Word (Word8)

-- The module mentions both, so the compiler can write both as one of them.
type Byte = Word8

widened :: Byte -> Int
widened = fromIntegral

alsoWidened :: Word8 -> Int
alsoWidened = fromIntegral
