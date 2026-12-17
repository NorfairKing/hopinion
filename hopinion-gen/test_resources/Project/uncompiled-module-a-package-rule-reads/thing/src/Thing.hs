{-# LANGUAGE DeriveGeneric #-}

module Thing where

import Data.Validity
import GHC.Generics (Generic)

newtype Percentage = Percentage Int
  deriving (Generic)

instance Validity Percentage where
  validate (Percentage i) = declare "is at most 100" (i <= 100)
