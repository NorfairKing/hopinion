module Hopinion.Check.Hs.ShowTypeApplication.Fact
  ( UntypedShow (..),
  )
where

import Data.Text (Text)
import Hopinion.Facts.Place

-- | One use of a function that renders whatever type it is handed, without a
-- type application that says which type that is.
data UntypedShow = UntypedShow
  { -- | The function, by its name without the qualifier, so a finding can say
    -- which of the rule's functions this is.
    untypedShowFunction :: !Text,
    untypedShowSpan :: !Span,
    untypedShowScope :: !ScopeKey
  }
