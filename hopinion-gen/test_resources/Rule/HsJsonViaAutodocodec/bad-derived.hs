{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}

module Derived where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic, Generically (..))

data Anyclass = Anyclass {anyclassName :: Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON)

data Unspecified = Unspecified {unspecifiedName :: Text}
  deriving (Generic, ToJSON, FromJSON)

-- A newtype's representation is a format nothing documents.
newtype Wrapped = Wrapped Text
  deriving newtype (ToJSON, FromJSON)

data ViaGeneric = ViaGeneric {viaGenericName :: Text}
  deriving stock (Generic)
  deriving (ToJSON, FromJSON) via (Generically ViaGeneric)

data Standalone = Standalone {standaloneName :: Text}
  deriving stock (Generic)

deriving anyclass instance ToJSON Standalone

deriving anyclass instance FromJSON Standalone
