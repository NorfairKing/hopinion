{-# OPTIONS_GHC -Wno-orphans #-}

module Thing.Gen () where

import Data.GenValidity (GenValid)
import Thing

instance GenValid Written

instance GenValid Colour
