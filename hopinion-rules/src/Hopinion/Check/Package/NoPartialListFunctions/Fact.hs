module Hopinion.Check.Package.NoPartialListFunctions.Fact (Candidate (..)) where

import Data.Text (Text)
import Hopinion.Facts.Name
import Hopinion.Facts.Place

-- | One use of a name spelled like one of the partial functions.
--
-- Which function it is takes the compiler: @head@ is Prelude's in one module
-- and 'Data.List.NonEmpty.head' in the next.
-- An import can qualify a name and never rename it, so a use of a partial
-- function is always spelled like one.
data Candidate = Candidate
  { candidateName :: !Text,
    -- | The name as written, with its qualifier and any backticks or
    -- parentheses, because that is the code the compiler resolved.
    candidateSpan :: !Span,
    -- | The declaration it is written in, if any, which is what a suppression
    -- names.
    candidateDecl :: !(Maybe DeclName)
  }
