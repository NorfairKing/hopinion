module Thing where

import Data.Word (Word8)

type Count = Int

narrowed :: [Count] -> [Word8]
narrowed = map fromIntegral

alsoNarrowed :: [Int] -> [Word8]
alsoNarrowed = map fromIntegral
