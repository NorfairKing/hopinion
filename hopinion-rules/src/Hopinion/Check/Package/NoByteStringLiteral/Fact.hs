module Hopinion.Check.Package.NoByteStringLiteral.Fact (FromStringSite (..)) where

import Hopinion.Facts.Name
import Hopinion.Facts.Place

-- | One piece of code that could be a call of @fromString@: a string literal, a
-- quasi-quote, or the name @fromString@ itself.
--
-- Not every such token is code: the package of an @import "pkg"@, the entity
-- of a @foreign import@, the text of a pragma and a @fromString@ in an import
-- list are tokens too.
-- Whether the code is a call, and at which type, takes the compiler, which
-- hands no instance to any of those.
data FromStringSite = FromStringSite
  { fromStringSiteSpan :: !Span,
    -- | The declaration it is written in, if any, which is what a suppression
    -- names.
    fromStringSiteDecl :: !(Maybe DeclName)
  }
