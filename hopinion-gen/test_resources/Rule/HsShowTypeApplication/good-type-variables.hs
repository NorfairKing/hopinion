{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module GoodTypeVariables where

describeAll :: forall a. (Show a) => [a] -> [String]
describeAll = map (show @a)

newtype Box a = Box [a]

class Describe f where
  describeEach :: f -> [String]

instance (Show a) => Describe (Box a) where
  describeEach (Box xs) = map (show @a) xs
