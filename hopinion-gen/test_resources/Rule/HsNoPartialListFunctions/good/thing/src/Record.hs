module Record where

import Prelude hiding (head, tail)

-- Fields of the project's own, spelled like the partial functions.
data R = R
  { head :: Int,
    tail :: [Int]
  }
