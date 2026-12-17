module Thing where

import Data.ByteString (ByteString)

-- OverloadedStrings is on through the cabal file's default-extensions.
strict :: ByteString
strict = "café"
