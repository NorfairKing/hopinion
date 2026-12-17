module Hopinion.Check.Hs.StrictFields.Fact
  ( LazyFieldName (..),
    LazyBecause (..),
    LazyField (..),
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Hopinion.Facts.Place

-- | How a finding names the field it is about.
--
-- A record field has a name of its own, and one declaration can give several
-- names one type, which is still one field to annotate.
-- A positional field has only its place, so it is named by its constructor
-- and its position, counted from one.
data LazyFieldName
  = LazyFieldNameRecord !(NonEmpty Text)
  | LazyFieldNamePositional !Text !Word

-- | What makes a field lazy, which is what a fix has to undo.
--
-- GHC refuses a @~@ on a field unless StrictData is on, so a field with one is
-- in a module where it is strict once the @~@ is gone.
data LazyBecause
  = LazyBecauseUnmarked
  | LazyBecauseTilde

-- | One field of a data declaration that is lazy.
--
-- The span is the field alone, because the field alone is what changes.
data LazyField = LazyField
  { lazyFieldName :: !LazyFieldName,
    lazyFieldBecause :: !LazyBecause,
    lazyFieldSpan :: !Span,
    lazyFieldScope :: !ScopeKey
  }
