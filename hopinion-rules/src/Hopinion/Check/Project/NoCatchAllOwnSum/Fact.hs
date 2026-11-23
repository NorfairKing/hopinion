module Hopinion.Check.Project.NoCatchAllOwnSum.Fact
  ( CatchAll (..),
    SumType (..),
  )
where

import Data.Text (Text)
import Hopinion.Facts.Name
import Hopinion.Facts.Place

-- | One top-level pattern that matches whatever the alternatives beside it do
-- not, where another of them takes the same value apart by constructor.
--
-- Which type that value has is not written in the source, so this is every
-- such pattern, whatever it matches on.
-- The span is the wildcard or the variable alone, because that is the code the
-- compiler gave the value's type to.
data CatchAll = CatchAll
  { catchAllSpan :: !Span,
    -- | The declaration it is written in, if any, which is what a suppression
    -- names.
    catchAllDecl :: !(Maybe DeclName)
  }

-- | One data type a module declares with more than one constructor.
newtype SumType = SumType
  { unSumType :: Text
  }
