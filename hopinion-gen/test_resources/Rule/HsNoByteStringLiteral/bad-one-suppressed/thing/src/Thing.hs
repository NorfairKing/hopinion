{-# LANGUAGE OverloadedStrings #-}

module Thing where

import Data.ByteString (ByteString)

-- [allow:HsNoByteStringLiteral] Shows that the suppression covers this declaration alone.
suppressed :: ByteString
suppressed = "suppressed"

reported :: ByteString
reported = "reported"
