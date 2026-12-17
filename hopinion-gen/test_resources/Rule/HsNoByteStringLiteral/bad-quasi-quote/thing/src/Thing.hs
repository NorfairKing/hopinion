{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Thing where

import Data.ByteString (ByteString)
import Quoter (str)
import qualified Quoter

quoted :: ByteString
quoted = [str|héllo|]

qualified :: ByteString
qualified = [Quoter.str|héllo|]

multiline :: ByteString
multiline =
  [str|héllo
world|]
