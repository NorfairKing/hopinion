-- | Synonyms the way http-types writes them.
module Types (Method, HeaderName) where

import Data.ByteString (ByteString)
import Data.CaseInsensitive (CI)

type Method = ByteString

type HeaderName = CI ByteString
