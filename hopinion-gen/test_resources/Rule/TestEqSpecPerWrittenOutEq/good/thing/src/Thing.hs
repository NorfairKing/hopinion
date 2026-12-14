{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

module Thing where

import Data.Validity (Validity)
import GHC.Generics (Generic)

-- The compiler wrote these against the fields, so they are lawful whenever the
-- fields' instances are.
data Derived = Derived
  deriving (Show, Eq)

data Standalone = Standalone
  deriving (Show)

deriving instance Eq Standalone

-- Written out, and tested.
data Written = Written
  deriving (Show, Generic)

instance Validity Written

instance Eq Written where
  _ == _ = True

-- Nobody typed this one: a splice generated it.
data Generated = Generated
  deriving (Show)

$([d|instance Eq Generated where _ == _ = True|])
