{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TemplateHaskell #-}

module Thing where

import Data.Hashable (Hashable (..))
import Data.Validity (Validity)
import GHC.Generics (Generic)

-- The compiler wrote this against the fields, so it is lawful whenever the
-- fields' instances are.
data Derived = Derived
  deriving stock (Show, Eq, Generic)
  deriving anyclass (Hashable)

-- Written out, and tested.
data Written = Written
  deriving (Show, Eq, Generic)

instance Validity Written

instance Hashable Written where
  hashWithSalt salt _ = salt

-- Nobody typed this one: a splice generated it.
data Generated = Generated
  deriving (Show, Eq)

$([d|instance Hashable Generated where hashWithSalt salt _ = salt|])
