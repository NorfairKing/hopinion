{-# LANGUAGE TypeApplications #-}

module Good where

import qualified Data.Text as T
import Text.Show.Pretty (ppShow)

newtype Secret = Secret String

-- Defining show is not using it.
instance Show Secret where
  show _ = "<secret>"

describe :: Int -> String
describe n = concat ["n = ", show @Int n]

describeText :: Int -> T.Text
describeText n = T.show @Int n

describeAll :: [Int] -> [String]
describeAll = map (show @Int)

describeMaybe :: Maybe Int -> Maybe String
describeMaybe m = (show) @Int <$> m

pretty :: [Int] -> String
pretty = ppShow @[Int]
