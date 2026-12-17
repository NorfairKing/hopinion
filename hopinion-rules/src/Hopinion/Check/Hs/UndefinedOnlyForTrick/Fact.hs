module Hopinion.Check.Hs.UndefinedOnlyForTrick.Fact (StrayUndefined (..)) where

import Hopinion.Facts.Place

-- | One use of @undefined@ that is not the right-hand side of the undefined
-- trick.
--
-- The span covers the @undefined@ alone, because that is what has to go.
data StrayUndefined = StrayUndefined
  { strayUndefinedSpan :: !Span,
    strayUndefinedScope :: !ScopeKey
  }
