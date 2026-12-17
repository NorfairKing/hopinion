{-# LANGUAGE OverloadedStrings #-}

module Thing where

import Data.ByteString (ByteString)
import Data.CaseInsensitive (CI)

header :: CI ByteString
header = "Content-Type"
