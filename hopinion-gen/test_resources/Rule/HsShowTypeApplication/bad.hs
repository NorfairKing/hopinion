{-# LANGUAGE TypeApplications #-}

module Bad where

import qualified Data.Text as T
import Text.Show.Pretty (ppShow)

describe :: Int -> String
describe n = concat ["n = ", show n]

describeText :: Int -> T.Text
describeText n = T.show n

describeAll :: [Int] -> [String]
describeAll = map show

describeMaybe :: Maybe Int -> Maybe String
describeMaybe m = show <$> m

describeMaybeParenthesised :: Maybe Int -> Maybe String
describeMaybeParenthesised m = (show) <$> m

describeLength :: [Int] -> String
describeLength = show . length

pretty :: [Int] -> String
pretty = ppShow
