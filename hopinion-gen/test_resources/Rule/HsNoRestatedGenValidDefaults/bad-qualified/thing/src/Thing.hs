{-# LANGUAGE DeriveGeneric #-}

module Thing where

import qualified Data.GenValidity as GenValidity
import qualified Data.Validity as Validity
import GHC.Generics (Generic)

data Colour = Red | Green
  deriving (Generic)

instance Validity.Validity Colour

instance GenValidity.GenValid Colour where
  shrinkValid = GenValidity.shrinkValidStructurally

data Shape = Circle | Square
  deriving (Generic)

instance Validity.Validity Shape

instance GenValidity.GenValid Shape where
  shrinkValid = filter Validity.isValid . GenValidity.shrinkValidStructurallyWithoutExtraFiltering
