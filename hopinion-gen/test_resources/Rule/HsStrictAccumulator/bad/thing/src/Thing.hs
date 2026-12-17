{-# LANGUAGE TypeApplications #-}

module Thing where

import qualified Data.ByteString as BS
import qualified Data.Foldable as F
import qualified Data.Foldable1 as F1
import qualified Data.HashMap.Strict as HM
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Monoid (Product (..), Sum (..))
import Data.Semigroup (Max (..), Min (..))
import qualified Data.Map.Strict as MapStrict
import qualified Data.Semigroup as S
import qualified Data.Text as Text
import qualified Data.Vector as V

total :: [Int] -> Int
total = foldl (+) 0

totalOfMap :: Map String Int -> Int
totalOfMap = Map.foldl (+) 0

totalOfSums :: [Int] -> Int
totalOfSums xs = getSum (foldMap Sum xs)

totalPointFree :: [Int] -> Int
totalPointFree = getSum . foldMap Sum

productApplied :: [Int] -> Int
productApplied xs = getProduct (foldMap @[] Product xs)

largest :: Map String Int -> Int
largest = getMax . foldMap Max

smallest :: [Int] -> Int
smallest xs = getMin $ foldMap Min xs

qualifiedFoldMap :: [Int] -> Int
qualifiedFoldMap xs = getSum (F.foldMap Sum xs)

fromSemigroup :: [Int] -> Int
fromSemigroup xs = S.getSum (foldMap S.Sum xs)

infixFoldMap :: [Int] -> Int
infixFoldMap xs = getSum (Sum `foldMap` xs)

parenthesised :: [Int] -> Int
parenthesised xs = getSum ((foldMap) Sum xs)

type Total = Sum Int

throughSynonym :: [Int] -> Total
throughSynonym = foldMap Sum

pairOfTotals :: [Int] -> (Int, Int)
pairOfTotals = foldl (\(s, n) x -> (s + x, n + 1)) (0, 0)

largestFirst :: [Int] -> Int
largestFirst = foldl1 max

keyedTotal :: Map Int Int -> Int
keyedTotal = Map.foldlWithKey (\acc k v -> acc + k * v) 0

strictMapTotal :: Map Int Int -> Int
strictMapTotal = MapStrict.foldl (+) 0

textLength :: Text.Text -> Int
textLength = Text.foldl (\n _ -> n + 1) 0

bytesTotal :: BS.ByteString -> Int
bytesTotal = BS.foldl (\n w -> n + fromIntegral w) 0

vectorTotal :: V.Vector Int -> Int
vectorTotal = V.foldl (+) 0

vectorSums :: V.Vector Int -> Int
vectorSums = getSum . V.foldMap Sum

polymorphicTotal :: (Num a) => [a] -> a
polymorphicTotal = getSum . foldMap Sum

hashMapTotal :: HM.HashMap Int Int -> Int
hashMapTotal = HM.foldl (+) 0

nonEmptyLargest :: NonEmpty Int -> Int
nonEmptyLargest = F1.foldl1 max
