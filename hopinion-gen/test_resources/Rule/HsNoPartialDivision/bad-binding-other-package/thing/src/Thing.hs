module Thing where

import Limits (noLimit)
import Units (mib)

byZero :: Int -> Int
byZero n = n `rem` noLimit

-- Two other packages have a module of this name, so its value is not known.
ambiguous :: Int -> Int
ambiguous n = n `div` mib
