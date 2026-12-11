{-# LANGUAGE TemplateHaskell #-}

module Spliced where

import qualified Data.Aeson.TH as TH
import Data.Aeson.TH
import Data.Text (Text)

data Person = Person {personName :: Text}

deriveJSON defaultOptions ''Person

data Pet = Pet {petName :: Text}

$(deriveToJSON defaultOptions ''Pet)

$(TH.deriveFromJSON defaultOptions ''Pet)
