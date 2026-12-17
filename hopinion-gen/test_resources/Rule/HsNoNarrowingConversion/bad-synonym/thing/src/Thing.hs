module Thing where

import Data.Word (Word8)

type Count = Int

narrowed :: Count -> Word8
narrowed = fromIntegral

alsoNarrowed :: Int -> Word8
alsoNarrowed = fromIntegral
