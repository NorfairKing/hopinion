{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Package.StrictAccumulator.Fact
  ( LazyFold (..),
    lazyFoldNamed,
    lazyFoldName,
    alternativeModuleOf,
    ImportOf (..),
    ImportList (..),
    LazyFoldUse (..),
  )
where

import Data.Text (Text)
import Hopinion.Facts.Name
import Hopinion.Facts.Place

-- | A fold that can leave its accumulator unevaluated, by how the compiler
-- tells whether this use of it does.
--
-- A left fold is lazy whenever it is a library's lazy one rather than a strict
-- one or a local variable of the same name, and a foldMap only into some
-- monoids, both of which take the compiler to tell.
data LazyFold
  = LazyFoldl
  | LazyFoldl1
  | LazyFoldlWithKey
  | LazyFoldMap

lazyFoldNamed :: Text -> Maybe LazyFold
lazyFoldNamed = \case
  "foldl" -> Just LazyFoldl
  "foldl1" -> Just LazyFoldl1
  "foldlWithKey" -> Just LazyFoldlWithKey
  "foldMap" -> Just LazyFoldMap
  _ -> Nothing

-- | The name the fold is written with, which is what the compiler is asked
-- about and what a finding says.
lazyFoldName :: LazyFold -> Text
lazyFoldName = \case
  LazyFoldl -> "foldl"
  LazyFoldl1 -> "foldl1"
  LazyFoldlWithKey -> "foldlWithKey"
  LazyFoldMap -> "foldMap"

-- | The module a strict replacement comes from when the module a fold comes
-- from may not have one: the Prelude has no @foldMap'@.
alternativeModuleOf :: LazyFold -> Maybe Text
alternativeModuleOf = \case
  LazyFoldl -> Nothing
  LazyFoldl1 -> Nothing
  LazyFoldlWithKey -> Nothing
  LazyFoldMap -> Just "Data.Foldable"

-- | One import of a module, as far as writing another name through it goes.
data ImportOf = ImportOf
  { importOfModule :: !Text,
    -- | What a name it brings in has to be qualified with, if anything.
    importOfQualifier :: !(Maybe Text),
    importOfList :: !ImportList
  }

-- | Whether a name has to be added to an import before it can be written
-- through it.
data ImportList
  = -- | No import list, or one of names it hides.
    ImportListOpen
  | ImportListExplicit

-- | One use of such a fold, by name, wherever it is written.
--
-- The span is the name alone, because that is the code the compiler names and
-- hands the fold's instances to.
data LazyFoldUse = LazyFoldUse
  { lazyFoldUseFold :: !LazyFold,
    lazyFoldUseSpan :: !Span,
    -- | The declaration it is written in, if any, which is what a suppression
    -- names.
    lazyFoldUseDecl :: !(Maybe DeclName),
    -- | The module name or alias it is written qualified with, if any.
    lazyFoldUseQualifier :: !(Maybe Text),
    -- | The import it is written through, when the module's imports alone
    -- tell which: the one its qualifier names, or the one whose import list
    -- names it.
    lazyFoldUseOrigin :: !(Maybe ImportOf),
    -- | How the module imports the module a strict replacement comes from
    -- when that is not necessarily the module the fold comes from, if it
    -- imports it at all.
    lazyFoldUseAlternative :: !(Maybe ImportOf)
  }
