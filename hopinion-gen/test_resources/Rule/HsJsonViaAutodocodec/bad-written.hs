{-# LANGUAGE OverloadedStrings #-}

module Written where

import Autodocodec (HasCodec (..), dimapCodec, toJSONViaCodec)
import Data.Aeson
import qualified Data.Aeson as JSON
import Data.Text (Text)
import Data.Yaml.Builder (ToYaml (..), string)

newtype Name = Name Text

instance ToJSON Name where
  toJSON (Name t) = toJSON t

instance JSON.FromJSON Name where
  parseJSON = withText "Name" (pure . Name)

-- Generic defaults, with no method written at all.
data Person = Person {personName :: Text}

instance ToJSON Person

instance FromJSON Person

instance ToYaml Name where
  toYaml (Name t) = string t

-- Going through the codec by hand is what deriving via Autodocodec writes, so
-- it is written that way instead.
newtype Port = Port Int

instance HasCodec Port where
  codec = dimapCodec Port (\(Port p) -> p) codec

instance ToJSON Port where
  toJSON = toJSONViaCodec
