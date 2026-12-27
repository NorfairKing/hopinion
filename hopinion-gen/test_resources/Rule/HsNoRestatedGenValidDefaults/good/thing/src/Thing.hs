{-# LANGUAGE DeriveGeneric #-}

module Thing where

import Data.GenValidity
import GHC.Generics (Generic)
import Test.QuickCheck (choose, suchThat)

data User = User
  { userName :: String,
    userAge :: Int
  }
  deriving (Generic)

instance Validity User

instance GenValid User

newtype Percentage = Percentage Int
  deriving (Generic)

-- Reusing the structural check in a validation of its own is a decision.
instance Validity Percentage where
  validate p@(Percentage i) =
    mconcat
      [ genericValidate p,
        declare "is at most 100" (i <= 100)
      ]

-- Keeping fewer of the default's values than it would is a decision too.
instance GenValid Percentage where
  genValid = Percentage <$> choose (0, 100)
  shrinkValid p = take 1 (shrinkValidStructurally p)

data Colour = Red | Green
  deriving (Eq, Generic)

instance Validity Colour

-- So is keeping the unchecked values by something other than validity.
instance GenValid Colour where
  genValid = genValidStructurallyWithoutExtraChecking `suchThat` (/= Red)
  shrinkValid = filter (/= Red) . shrinkValidStructurallyWithoutExtraFiltering

data Shape = Circle | Square
  deriving (Generic)

instance Validity Shape

-- Shrinking to values that may not be valid is a decision, if a poor one.
instance GenValid Shape where
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering
