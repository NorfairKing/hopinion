{-# LANGUAGE DeriveGeneric #-}

module Thing where

import Data.GenValidity
import GHC.Generics (Generic)
import Test.QuickCheck (suchThat)

data Colour = Red | Green
  deriving (Generic)

instance Validity Colour

instance GenValid Colour where
  genValid = genValidStructurallyWithoutExtraChecking `suchThat` isValid

data Shape = Circle | Square
  deriving (Generic)

instance Validity Shape

instance GenValid Shape where
  genValid = suchThat genValidStructurallyWithoutExtraChecking isValid
