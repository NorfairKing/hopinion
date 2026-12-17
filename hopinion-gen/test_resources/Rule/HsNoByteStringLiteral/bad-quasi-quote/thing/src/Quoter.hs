module Quoter (str) where

import Language.Haskell.TH (litE, stringL)
import Language.Haskell.TH.Quote (QuasiQuoter (..))

str :: QuasiQuoter
str =
  QuasiQuoter
    { quoteExp = litE . stringL,
      quotePat = const (fail "str is only for expressions"),
      quoteType = const (fail "str is only for expressions"),
      quoteDec = const (fail "str is only for expressions")
    }
