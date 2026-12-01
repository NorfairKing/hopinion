{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Facts.Component
  ( ComponentKind (..),
    ModuleRole (..),
    componentKindText,
    parseComponentKind,
  )
where

import Data.Text (Text)
import Data.Validity
import Database.Persist (PersistField (..))
import Database.Persist.Sql (PersistFieldSql (..), SqlType (..))
import GHC.Generics (Generic)

data ComponentKind
  = ComponentKindLib
  | ComponentKindApp
  | ComponentKindTest
  | ComponentKindBench
  deriving stock (Show, Eq, Enum, Bounded, Generic)

instance Validity ComponentKind

-- | Whether a module is the one a component's @main-is@ names.
--
-- Usually that module is called @Main@, but @-main-is@ lets it be any module,
-- so its name does not say.
data ModuleRole
  = ModuleRoleEntryPoint
  | ModuleRoleOther
  deriving stock (Show, Eq, Generic)

instance Validity ModuleRole

instance PersistField ComponentKind where
  toPersistValue = toPersistValue . componentKindText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a component kind") Right (parseComponentKind t)

instance PersistFieldSql ComponentKind where
  sqlType _ = SqlString

componentKindText :: ComponentKind -> Text
componentKindText = \case
  ComponentKindLib -> "lib"
  ComponentKindApp -> "app"
  ComponentKindTest -> "test"
  ComponentKindBench -> "bench"

-- | What @--component@ accepts as well as what a row stores, so the spellings a
-- person can type are the spellings the store uses and there is one table of
-- them rather than two.
parseComponentKind :: Text -> Maybe ComponentKind
parseComponentKind t = lookup t [(componentKindText k, k) | k <- [minBound .. maxBound]]
