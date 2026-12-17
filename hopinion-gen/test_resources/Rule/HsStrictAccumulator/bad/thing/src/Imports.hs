-- Folds imported through import lists, and through no import of the module a
-- replacement comes from.
module Imports where

import Data.Foldable (toList)
import qualified Data.Map as M (Map, foldl)
import Data.Map.Strict (Map, foldlWithKey)
import Data.Monoid (Sum (..))
import qualified Data.Text as T (Text, foldl1)
import qualified Prelude as P
import Prelude

listedTotal :: M.Map Int Int -> Int
listedTotal = M.foldl (+) 0

listedKeyed :: Map Int Int -> Int
listedKeyed = foldlWithKey (\acc k v -> acc + k + v) 0

listedFoldable :: [Int] -> Int
listedFoldable = getSum . foldMap Sum

viaPrelude :: [Int] -> Int
viaPrelude = getSum . P.foldMap Sum

mapLargest :: Map Int Int -> Int
mapLargest = foldl1 max

textLargest :: T.Text -> Char
textLargest = T.foldl1 max

count :: [Int] -> Int
count = length . toList
