-- A project's own foldMap into Sum, which has no foldMap' beside it.
module OwnFoldMap where

import Data.Monoid (Sum (..))
import Prelude hiding (foldMap)

foldMap :: (Monoid m) => (a -> m) -> [a] -> m
foldMap f = foldr (\x acc -> f x <> acc) mempty

total :: [Int] -> Int
total = getSum . foldMap Sum
