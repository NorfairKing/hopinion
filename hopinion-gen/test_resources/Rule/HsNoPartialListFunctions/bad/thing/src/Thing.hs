{-# LANGUAGE ViewPatterns #-}

module Thing where

import Data.List (genericIndex)
import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Prelude as P
import Prelude

firstOf :: [Int] -> Int
firstOf = head

restOf :: [Int] -> [Int]
restOf = L.tail

allButLast :: [Int] -> [Int]
allButLast xs = init xs

lastOf :: [Int] -> Int
lastOf = last

third :: [Int] -> Int
third xs = xs !! 2

thirdPrefix :: [Int] -> Int
thirdPrefix xs = (!!) xs 2

thirdOf :: [[Int]] -> [Int]
thirdOf = map (!! 2)

indexInto :: [Int] -> Int -> Int
indexInto xs = (xs !!)

fourth :: [Int] -> Int
fourth xs = xs `genericIndex` (3 :: Integer)

firstViaPrelude :: [Int] -> Int
firstViaPrelude = P.head

firstViewed :: [Int] -> Int
firstViewed (head -> x) = x

firstChar :: T.Text -> Char
firstChar = T.head

restOfText :: T.Text -> T.Text
restOfText = T.tail

lastChar :: TL.Text -> Char
lastChar = TL.last

allButLastLazy :: TL.Text -> TL.Text
allButLastLazy = TL.init

secondOf :: NonEmpty Int -> Int
secondOf xs = xs NE.!! 1

secondPrefix :: NonEmpty Int -> Int
secondPrefix xs = (NE.!!) xs 1

class Firsty a where
  firsty :: a -> Int

newtype Ints = Ints [Int]

instance Firsty Ints where
  firsty (Ints xs) = head xs

lastOfBoth :: [Int] -> [Int] -> Int
lastOfBoth xs ys = lastOne + lastOther
  where
    lastOne = last xs
    lastOther = sum ys

suppressed :: [Int] -> Int
suppressed xs =
  -- [allow:HsNoPartialListFunctions] Spelled out to show that a suppression covers one use.
  head xs

firstParenthesised :: [Int] -> Int
firstParenthesised xs = (head) xs

restParenthesised :: [Int] -> [Int]
restParenthesised xs = (L.tail) xs

fifthOf :: [[Int]] -> [Int]
fifthOf = map (`genericIndex` (4 :: Integer))

forever :: [Int] -> [Int]
forever = cycle
