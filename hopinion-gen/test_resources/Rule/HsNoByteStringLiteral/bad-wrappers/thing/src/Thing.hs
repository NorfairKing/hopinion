{-# LANGUAGE OverloadedStrings #-}

module Thing where

import Data.ByteString (ByteString)
import Data.Functor.Const (Const)
import Data.Functor.Identity (Identity)

identity :: Identity ByteString
identity = "identity"

constant :: Const ByteString ()
constant = "constant"
