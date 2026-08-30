{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The types. Everything else in hopinion is a function between them.
--
-- These cross a process boundary between the package layer and the project
-- layer, so they carry codecs and a version stamp. Producer and consumer are
-- the same binary within one evaluation, so the version fields turn a mismatch
-- into a loud failure rather than reading old facts.
--
-- **A type belongs to whatever gives it meaning, and lives here only when
-- nothing does.** A rule's own facts are in that rule's module, in the table it
-- brought; what a comment is about is in 'Hopinion.Comment'. What is left is
-- what extraction produces and more than one thing reads. The suppression types
-- are here for a duller reason: 'Hopinion.Annotation' needs 'Finding', and
-- moving them there would make the two modules import each other.
module Hopinion.Facts
  ( module Hopinion.Facts.Name,
    module Hopinion.Facts.Place,
    module Hopinion.Facts.Decl,
    ComponentKind (..),
    ParseOutcome (..),
    InstanceOrigin (..),
    InstanceFact (..),
    ModuleContext (..),
    componentKindText,
    parseComponentKind,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Validity
import Data.Validity.Aeson ()
import Data.Validity.Containers ()
import Data.Validity.Path ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Hopinion.Facts.Decl
import Hopinion.Facts.Name
import Hopinion.Facts.Place

data ComponentKind
  = ComponentLib
  | ComponentApp
  | ComponentTest
  | ComponentBench
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ComponentKind)

instance Validity ComponentKind

instance HasCodec ComponentKind where
  codec =
    named "ComponentKind" $
      stringConstCodec
        ( (ComponentLib, "lib")
            :| [(ComponentApp, "app"), (ComponentTest, "test"), (ComponentBench, "bench")]
        )

-- | Kept in the facts rather than thrown away, because the project layer must
-- treat an unparsed module as an error rather than as a module with no
-- declarations.
data ParseOutcome
  = ParsedOk
  | ParseFailed !Position !Text
  | -- | The module is real and its source is not Haskell: a preprocessor
    -- generates it at build time. Neither a parse failure nor a module that
    -- vanished, so it must be neither reported nor silently dropped.
    NotHaskellSource
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ParseOutcome)

instance Validity ParseOutcome

instance HasCodec ParseOutcome where
  codec =
    named "ParseOutcome" $
      dimapCodec fromEither toEither $
        disjointEitherCodec
          (stringConstCodec ((ParsedOk, "ok") :| [(NotHaskellSource, "not-haskell-source")]))
          ( object "ParseFailed" $
              (,)
                <$> requiredField "loc" "where the parse failed" .= fst
                <*> requiredField "message" "why the parse failed" .= snd
          )
    where
      fromEither = either id (uncurry ParseFailed)
      toEither = \case
        ParsedOk -> Left ParsedOk
        NotHaskellSource -> Left NotHaskellSource
        ParseFailed l m -> Right (l, m)

-- | A closed sum on purpose: a further form forces every site to be
-- reconsidered rather than falling into a catch-all, and a missed form is a
-- silently unsatisfied obligation.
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
  deriving (FromJSON, ToJSON) via (Autodocodec InstanceOrigin)

instance Validity InstanceOrigin

instance HasCodec InstanceOrigin where
  codec =
    named "InstanceOrigin" $
      dimapCodec fromEither toEither $
        disjointEitherCodec
          ( stringConstCodec
              ( (OriginInstanceDecl, "instance-decl")
                  :| [ (OriginStandaloneDeriving, "standalone-deriving"),
                       (OriginDerivingStock, "deriving-stock"),
                       (OriginDerivingNewtype, "deriving-newtype"),
                       (OriginDerivingAnyclass, "deriving-anyclass"),
                       (OriginDerivingUnspecified, "deriving-unspecified")
                     ]
              )
          )
          (object "OriginDerivingVia" (requiredField "via" "the representation type of a via clause"))
    where
      fromEither = either id OriginDerivingVia
      toEither = \case
        OriginDerivingVia v -> Right v
        other -> Left other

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
  deriving (FromJSON, ToJSON) via (Autodocodec InstanceFact)

instance Validity InstanceFact

instance HasCodec InstanceFact where
  codec =
    object "InstanceFact" $
      InstanceFact
        <$> requiredField "class" "the class being instantiated" .= instanceFactClass
        <*> requiredField "type" "the head type constructor" .= instanceFactType
        <*> requiredField "origin" "which syntactic form it arrived in" .= instanceFactOrigin
        <*> requiredField "span" "where it is" .= instanceFactSpan
        <*> requiredField "scope" "the scope an annotation about it attaches to" .= instanceFactScope

-- | Everything the parser saw about one module.
--
-- Never serialised, and that is the point: a rule that reads one runs in the
-- process that produced it, so a fact it turns straight into a finding is never
-- written down. What a rule does have to carry, that rule says.
data ModuleContext = ModuleContext
  { moduleContextModule :: !ModuleKey,
    moduleContextPath :: !RelPath,
    moduleContextComponent :: !ComponentKind,
    -- | Which component, by name, so that two modules GHC both calls Main are
    -- two modules here as well.
    moduleContextComponentName :: !ComponentName,
    moduleContextInstances :: ![InstanceFact],
    moduleContextOutcome :: !ParseOutcome
  }
  deriving stock (Show, Eq, Generic)

instance Validity ModuleContext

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
