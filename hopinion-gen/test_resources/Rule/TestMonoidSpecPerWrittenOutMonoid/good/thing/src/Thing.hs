{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

module Thing where

import Data.Monoid (Sum (..))
import Data.Validity (Validity)
import GHC.Generics (Generic)

-- The compiler wrote these against the representation, so they are lawful
-- whenever its instances are.
newtype Derived = Derived [Int]
  deriving (Show, Eq)
  deriving newtype (Semigroup, Monoid)

newtype Via = Via Int
  deriving (Show, Eq)
  deriving (Semigroup, Monoid) via (Sum Int)

-- Written out, and tested.
newtype Written = Written [Int]
  deriving (Show, Eq, Generic)

instance Validity Written

instance Semigroup Written where
  Written a <> Written b = Written (a ++ b)

instance Monoid Written where
  mempty = Written []

-- A Semigroup alone has no law spec to oblige.
newtype OnlySemigroup = OnlySemigroup [Int]
  deriving (Show, Eq)

instance Semigroup OnlySemigroup where
  OnlySemigroup a <> OnlySemigroup b = OnlySemigroup (a ++ b)

-- Nobody typed this one: a splice generated it.
newtype Generated = Generated [Int]
  deriving (Show, Eq)
  deriving newtype (Semigroup)

$([d|instance Monoid Generated where mempty = Generated []|])
