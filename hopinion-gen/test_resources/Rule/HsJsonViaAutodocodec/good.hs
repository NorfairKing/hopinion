{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}

module Good where

import qualified Autodocodec as AD
import Autodocodec
import Autodocodec.Yaml (AutodocodecYaml (..))
import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.Text (Text)
import Data.Time (Day)
import Data.Yaml.Builder (ToYaml)

data Person = Person
  { personName :: !Text,
    personAge :: !(Maybe Int)
  }
  deriving (FromJSON, ToJSON) via (Autodocodec Person)
  deriving (ToYaml) via (AutodocodecYaml Person)

instance HasCodec Person where
  codec =
    object "Person" $
      Person
        <$> requiredField "name" "what the person is called" .= personName
        <*> optionalField "age" "how old the person is" .= personAge

-- Qualified or not, the wrapper is autodocodec's.
newtype Name = Name {unName :: Text}
  deriving (FromJSON, ToJSON) via (AD.Autodocodec Name)

instance HasCodec Name where
  codec = dimapCodec Name unName codec

-- Autodocodec has no codec for map keys: its codec for a map asks aeson for
-- these, so they stay written.
instance ToJSONKey Name

instance FromJSONKey Name

-- A type declared elsewhere derives its instances the same way, standalone.
deriving via (Autodocodec Day) instance ToJSON Day

deriving via (Autodocodec Day) instance FromJSON Day
