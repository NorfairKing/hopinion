{-# LANGUAGE OverloadedStrings #-}

module Thing where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)

type Method = ByteString

method :: Method
method = "GET"

plain :: ByteString
plain = "plain"

lazy :: LazyByteString
lazy = "lazy"
