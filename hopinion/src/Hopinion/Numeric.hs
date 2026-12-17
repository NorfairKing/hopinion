-- | Monomorphic numeric conversions, which replace 'fromIntegral' so that what
-- a conversion does to a value that does not fit is written down once, in its
-- name and here.
module Hopinion.Numeric
  ( intToWordClamped,
    wordToIntClamped,
  )
where

import Data.Bits (toIntegralSized)
import Data.Maybe (fromMaybe)

-- | Convert 'Int' to 'Word', giving 0 for negative values instead of wrapping
-- around.
intToWordClamped :: Int -> Word
intToWordClamped = fromMaybe 0 . toIntegralSized

-- | Convert 'Word' to 'Int', giving 'maxBound' for values above it instead of
-- wrapping around.
wordToIntClamped :: Word -> Int
wordToIntClamped = fromMaybe maxBound . toIntegralSized
