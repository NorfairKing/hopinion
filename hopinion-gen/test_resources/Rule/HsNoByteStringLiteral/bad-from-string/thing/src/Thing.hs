module Thing where

import Data.ByteString (ByteString)
import Data.String (fromString)
import qualified Data.String as String

-- fromString truncates whether or not OverloadedStrings is on.
unqualified :: String -> ByteString
unqualified s = fromString s

qualified :: String -> ByteString
qualified = String.fromString
