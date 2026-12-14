{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

module Thing where

import Data.Validity (Validity)
import GHC.Generics (Generic)

-- The compiler wrote these against the fields, so they are lawful whenever the
-- fields' instances are.
data Derived = Derived
  deriving (Show, Eq, Ord)

data Standalone = Standalone
  deriving (Show, Eq)

deriving instance Ord Standalone

-- Written out, and tested.
data Written = Written
  deriving (Show, Eq, Generic)

instance Validity Written

instance Ord Written where
  compare _ _ = EQ

-- Nobody typed this one: a splice generated it.
data Generated = Generated
  deriving (Show, Eq)

$([d|instance Ord Generated where compare _ _ = EQ|])
