{-# LANGUAGE TemplateHaskellQuotes #-}

module Quoter (utf8) where

import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Language.Haskell.TH (Exp, Q, appE, litE, stringL, varE)
import Language.Haskell.TH.Quote (QuasiQuoter (..))

-- | Quotes text and encodes it as UTF-8, so its expansion is a ByteString
-- that no fromString built.
utf8 :: QuasiQuoter
utf8 =
  QuasiQuoter
    { quoteExp = encoded,
      quotePat = const (fail "utf8 is only for expressions"),
      quoteType = const (fail "utf8 is only for expressions"),
      quoteDec = const (fail "utf8 is only for expressions")
    }

encoded :: String -> Q Exp
encoded s = appE (varE 'TE.encodeUtf8) (appE (varE 'T.pack) (litE (stringL s)))
