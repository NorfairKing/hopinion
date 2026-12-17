{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Thing where

import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.CaseInsensitive (CI)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Language.Haskell.TH (Exp, Q)
import Quoter (utf8)

text :: Text
text = "café"

string :: String
string = "string"

encoded :: ByteString
encoded = TE.encodeUtf8 "café"

-- A Builder's fromString encodes as UTF-8, so nothing is truncated.
builder :: Builder
builder = "builder"

caseInsensitiveText :: CI Text
caseInsensitiveText = "Content-Type"

quotedThenEncoded :: ByteString
quotedThenEncoded = [utf8|héllo|]

-- A quote is code that has not been given a type yet, so no fromString is
-- chosen for the literal in it here.
quotedCode :: Q Exp
quotedCode = [|"x"|]

isGreeting :: Text -> Bool
isGreeting t = case t of
  "hello" -> True
  _ -> False

fromStringAtText :: String -> Text
fromStringAtText = fromString
