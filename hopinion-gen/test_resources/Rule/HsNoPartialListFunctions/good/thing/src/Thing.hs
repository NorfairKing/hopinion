module Thing where

import Data.List.NonEmpty (NonEmpty (..), head)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Record (R)
import qualified Record
import Prelude hiding (head, last)

firstOf :: NonEmpty Int -> Int
firstOf = head

restOf :: NonEmpty Int -> [Int]
restOf = NE.tail

allButLast :: NonEmpty Int -> [Int]
allButLast = NE.init

lastOf :: NonEmpty Int -> Int
lastOf = NE.last

-- The project's own function of that name, which is total.
last :: [Int] -> Int
last = sum

usesOwnLast :: Int
usesOwnLast = last [1, 2, 3]

fieldOf :: R -> Int
fieldOf = Record.head

otherFieldOf :: R -> [Int]
otherFieldOf r = Record.tail r

applied :: Int
applied = (\last -> last 3) negate

bound :: Int
bound = let init = 5 :: Int in init

firstMaybe :: [Int] -> Maybe Int
firstMaybe = listToMaybe

firstChar :: T.Text -> Maybe Char
firstChar t = fst <$> T.uncons t

everything :: NonEmpty Int
everything = 1 :| [2, 3]

foreverNonEmpty :: NonEmpty Int -> NonEmpty Int
foreverNonEmpty = NE.cycle
