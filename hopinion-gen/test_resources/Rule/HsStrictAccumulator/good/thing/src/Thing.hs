module Thing where

import Data.Conduit (ConduitT)
import qualified Data.Conduit.Combinators as C
import Data.Functor.Identity (Identity)
import Data.Map (Map)
import qualified Data.Map.Extra as Extra
import Data.Foldable (foldMap', foldl')
import Data.Monoid (Any (..), Endo (..), Sum (..))

newtype Lines = Lines [String]

instance Semigroup Lines where
  Lines a <> Lines b = Lines (a ++ b)

instance Monoid Lines where
  mempty = Lines []

total :: [Int] -> Int
total = foldl' (+) 0

totalOfSums :: [Int] -> Int
totalOfSums = getSum . foldMap' Sum

everything :: [[Int]] -> [Int]
everything = foldMap id

anyNegative :: [Int] -> Bool
anyNegative = getAny . foldMap (Any . (< 0))

composed :: [Int -> Int] -> Int -> Int
composed = appEndo . foldMap Endo

linesOf :: [String] -> Lines
linesOf = foldMap (\l -> Lines [l])

shown :: [Int] -> String
shown = foldMap show

foldedWith :: (Monoid m) => (Int -> m) -> [Int] -> m
foldedWith f = foldMap f

totalAndCount :: [Int] -> (Sum Int, Sum Int)
totalAndCount = foldMap (\x -> (Sum x, Sum 1))

conduitTotal :: ConduitT Int o Identity Int
conduitTotal = C.foldl (+) 0

localFoldl :: Int
localFoldl = let foldl = 3 in foldl

appliedTo :: ((Int -> Int -> Int) -> Int -> [Int] -> Int) -> Int
appliedTo foldl = foldl (+) 0 [1, 2, 3]

extraTotal :: Map Int Int -> Int
extraTotal = Extra.foldl (+) 0
