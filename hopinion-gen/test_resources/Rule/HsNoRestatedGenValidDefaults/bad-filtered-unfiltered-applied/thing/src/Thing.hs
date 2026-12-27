{-# LANGUAGE DeriveGeneric #-}

module Thing where

import Data.GenValidity
import GHC.Generics (Generic)

data Colour = Red | Green
  deriving (Generic)

instance Validity Colour

instance GenValid Colour where
  shrinkValid c = filter isValid (shrinkValidStructurallyWithoutExtraFiltering c)

data Shape = Circle | Square
  deriving (Generic)

instance Validity Shape

instance GenValid Shape where
  shrinkValid s = filter isValid $ shrinkValidStructurallyWithoutExtraFiltering s

data Size = Small | Large
  deriving (Generic)

instance Validity Size

instance GenValid Size where
  shrinkValid s = filter isValid . shrinkValidStructurallyWithoutExtraFiltering $ s

data Weight = Light | Heavy
  deriving (Generic)

instance Validity Weight

instance GenValid Weight where
  shrinkValid = \w -> filter isValid (shrinkValidStructurallyWithoutExtraFiltering w)
