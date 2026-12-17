{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

module Thing where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LB
import Data.ByteString.Short (ShortByteString)

strict :: ByteString
strict = "café"

lazy :: LB.ByteString
lazy = "lazy"

short :: ShortByteString
short = "short"

nested :: Maybe ByteString
nested = Just "nested"

multiline :: ByteString
multiline =
  """
  héllo
  world
  """

isGreeting :: ByteString -> Bool
isGreeting = \case
  "hello" -> True
  _ -> False

isFarewell :: ByteString -> Bool
isFarewell "goodbye" = True
isFarewell _ = False
