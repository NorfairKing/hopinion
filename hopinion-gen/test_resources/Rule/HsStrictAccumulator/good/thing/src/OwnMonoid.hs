module OwnMonoid where

import Data.Monoid (Sum (..))
import Prelude hiding (Monoid, foldMap)

class Monoid m where
  empty :: m
  combine :: m -> m -> m

instance Monoid (Sum Int) where
  empty = Sum 0
  combine (Sum a) (Sum b) = Sum (a + b)

foldMap :: (Monoid m) => (a -> m) -> [a] -> m
foldMap f = foldr (combine . f) empty

total :: [Int] -> Int
total = getSum . foldMap Sum
