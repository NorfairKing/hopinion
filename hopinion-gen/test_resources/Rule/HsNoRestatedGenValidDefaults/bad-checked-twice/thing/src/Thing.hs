{-# LANGUAGE DeriveGeneric #-}

module Thing where

import Data.GenValidity
import GHC.Generics (Generic)
import Test.QuickCheck (suchThat)

data Colour = Red | Green
  deriving (Generic)

instance Validity Colour

-- The structural functions already keep only valid values, so keeping only
-- the valid ones again is still the default.
instance GenValid Colour where
  genValid = genValidStructurally `suchThat` isValid
  shrinkValid c = filter isValid (shrinkValidStructurally c)
