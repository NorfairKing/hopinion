{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The types. Everything else in hopinion is a function between them.
--
-- A type belongs to whatever gives it meaning, and lives here only when nothing
-- does: what a comment is about is in "Hopinion.Comment", and what is left is
-- what extraction produces and more than one thing reads. The suppression types
-- are here for a duller reason: "Hopinion.Annotation" needs 'Finding', and
-- moving them there would make the two modules import each other.
module Hopinion.Facts
  ( module Hopinion.Facts.Name,
    module Hopinion.Facts.Place,
    module Hopinion.Facts.Decl,
    module Hopinion.Facts.Suppression,
    ComponentKind (..),
    ParseOutcome (..),
    InstanceOrigin (..),
    InstanceFact (..),
    NameFact (..),
    ModuleContext (..),
    moduleContextRef,
    componentKindText,
    parseComponentKind,
  )
where

import Data.Text (Text)
import Data.Validity
import Data.Validity.Aeson ()
import Data.Validity.Containers ()
import Data.Validity.Path ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Hopinion.Comment (CommentFact (..))
import Hopinion.Facts.Decl
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression
import Path (File, Path, Rel)

data ComponentKind
  = ComponentLib
  | ComponentApp
  | ComponentTest
  | ComponentBench
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

instance Validity ComponentKind

-- | Kept rather than thrown away, because a module that did not parse has to be
-- an error rather than a module with no declarations in it.
data ParseOutcome
  = ParsedOk
  | ParseFailed !Position !Text
  | -- | The module is real and its source is not Haskell: a preprocessor
    -- generates it at build time. Neither a parse failure nor a module that
    -- vanished, so it must be neither reported nor silently dropped.
    NotHaskellSource
  deriving stock (Show, Eq, Generic)

instance Validity ParseOutcome

-- | A closed sum on purpose: a further form forces every site to be
-- reconsidered rather than falling into a catch-all, and a form nobody
-- reconsidered is a rule quietly answering about the wrong thing.
--
-- 'OriginDerivingUnspecified' is a deriving clause with no strategy. Which one
-- GHC picks depends on the extensions in force, so recording it as stock would
-- be a guess.
data InstanceOrigin
  = OriginInstanceDecl
  | OriginStandaloneDeriving
  | OriginDerivingStock
  | OriginDerivingNewtype
  | OriginDerivingAnyclass
  | OriginDerivingVia !TypeHead
  | OriginDerivingUnspecified
  deriving stock (Show, Eq, Ord, Generic)

instance Validity InstanceOrigin

data InstanceFact = InstanceFact
  { instanceFactClass :: !Text,
    instanceFactType :: !TypeHead,
    instanceFactOrigin :: !InstanceOrigin,
    instanceFactSpan :: !Span,
    -- | Where an annotation about this instance has to go, which is also where
    -- the finding is reported.
    instanceFactScope :: !ScopeKey
  }
  deriving stock (Show, Eq, Generic)

instance Validity InstanceFact

-- | Which module this is, in which component, which is what a scope names.
moduleContextRef :: ModuleContext -> ModuleRef
moduleContextRef ctx =
  ModuleRef
    { moduleRefComponent = moduleContextComponentName ctx,
      moduleRefModule = moduleContextModule ctx
    }

-- | A capitalised name as the module's own tokens have it, and where an
-- annotation about it has to go.
--
-- Read off the tokens rather than off the parse tree, because the tokens are
-- where a name written in the code is already told apart from the same word in
-- a comment, in a string literal, or in the tail of a module name.
data NameFact = NameFact
  { nameFactText :: !Text,
    nameFactSpan :: !Span,
    nameFactScope :: !ScopeKey
  }
  deriving stock (Show, Eq, Generic)

instance Validity NameFact

-- | Everything the parser saw about one module.
--
-- Never serialised, and that is the point: a rule reads one in the process that
-- produced it, so a fact it turns straight into a finding is never written down.
data ModuleContext = ModuleContext
  { moduleContextModule :: !ModuleKey,
    moduleContextPath :: !(Path Rel File),
    moduleContextComponent :: !ComponentKind,
    -- | Which component, by name, so that two modules GHC both calls Main are
    -- two modules here as well.
    moduleContextComponentName :: !ComponentName,
    moduleContextInstances :: ![InstanceFact],
    moduleContextNames :: ![NameFact],
    moduleContextComments :: ![CommentFact],
    moduleContextAnnotations :: ![AnnotationFact],
    moduleContextAnnotationProblems :: ![AnnotationProblem],
    moduleContextOutcome :: !ParseOutcome
  }
  deriving stock (Show, Eq, Generic)

componentKindText :: ComponentKind -> Text
componentKindText = \case
  ComponentLib -> "lib"
  ComponentApp -> "app"
  ComponentTest -> "test"
  ComponentBench -> "bench"

-- | What @--component@ accepts, so the spellings a person can type are the
-- spellings this tool uses and there is one table of them rather than two.
parseComponentKind :: Text -> Maybe ComponentKind
parseComponentKind t = lookup t [(componentKindText k, k) | k <- [minBound .. maxBound]]
