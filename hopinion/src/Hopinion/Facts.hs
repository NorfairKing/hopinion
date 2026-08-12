{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The types. Everything else in hopinion is a function between them.
--
-- These cross a process boundary between the package layer and the project
-- layer, so they carry codecs and a version stamp. Both producer and consumer
-- are the same binary within one evaluation, so the version fields exist to
-- turn a mismatch into a loud failure rather than to read old facts.
--
-- **A type belongs to whatever gives it meaning, and lives here only when
-- nothing does.** A rule's own facts are in that rule's module, in the table it
-- brought. What a comment is and what it is about are in 'Hopinion.Comment',
-- which is the pass that decides attachment. Names, places and declarations are
-- leaves, re-exported here so that a module needing one need not import three.
--
-- What is left is what extraction produces and more than one thing reads: the
-- module context, the shape of an instance, the version stamps. The suppression
-- types are here for a duller reason, which is that
-- 'Hopinion.Annotation' needs 'Finding' to say what a suppression answers for,
-- and moving them there would make this module and that one import each other.
-- 'Finding' becoming a leaf would settle it.
module Hopinion.Facts
  ( module Hopinion.Facts.Name,
    module Hopinion.Facts.Place,
    module Hopinion.Facts.Decl,
    NonEmptyText,
    nonEmptyText,
    nonEmptyTextText,
    ComponentKind (..),
    ParseOutcome (..),
    InstanceOrigin (..),
    InstanceFact (..),
    AnnotationPrecision (..),
    Reason (..),
    adoptionReason,
    adoptionReasonText,
    AnnotationFact (..),
    AnnotationProblem (..),
    TypeAppFact (..),
    TemplateHaskellUse (..),
    CompiledModule (..),
    DeclaredInstance (..),
    ModuleContext (..),
    moduleContextRef,
    PackageRole (..),
    GenPackage (..),
    FormatVersion (..),
    currentFormatVersion,
    ToolVersion (..),
    currentToolVersion,
    componentKindText,
    parseComponentKind,
    packageRoleText,
    parsePackageRole,
    templateHaskellUseText,
    parseTemplateHaskellUse,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Validity
import Data.Validity.Aeson ()
import Data.Validity.Containers ()
import Data.Validity.Path ()
import Data.Validity.Text ()
import Database.Persist (PersistField (..), PersistValue (..))
import Database.Persist.Sql (PersistFieldSql (..), SqlType (..))
import GHC.Generics (Generic)
import Hopinion.Comment (CommentFact (..))
import Hopinion.Facts.Decl
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Hie (CompiledModule (..), DeclaredInstance (..))
import Hopinion.Rule.Id

-- | A suppression with no reason is a config exception with extra steps, so the
-- mandatory reason is unrepresentable to violate rather than checked at runtime.
--
-- Abstract on purpose: 'nonEmptyText' is the only way to make one, so a caller
-- cannot write the empty one by hand.
newtype NonEmptyText = NonEmptyText Text
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec NonEmptyText)

instance Validity NonEmptyText where
  validate net@(NonEmptyText t) =
    mconcat
      [ genericValidate net,
        declare "the text is not empty" (not (T.null t))
      ]

nonEmptyText :: Text -> Maybe NonEmptyText
nonEmptyText t = if T.null t then Nothing else Just (NonEmptyText t)

nonEmptyTextText :: NonEmptyText -> Text
nonEmptyTextText (NonEmptyText t) = t

instance HasCodec NonEmptyText where
  codec =
    named "NonEmptyText" $
      bimapCodec
        (maybe (Left "empty text where non-empty text was required") Right . nonEmptyText)
        nonEmptyTextText
        codec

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

-- | A closed sum on purpose: a seventh form forces every site to be
-- reconsidered rather than falling into a catch-all, and a missed form is a
-- silently unsatisfied obligation.
--
-- The seventh form, 'OriginDerivingUnspecified', is a deriving clause with no
-- strategy. Which strategy GHC picks then depends on the extensions in force,
-- so recording it as stock would be a guess.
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

data AnnotationPrecision
  = PrecisionFile
  | PrecisionDecl
  | PrecisionStatement !Span
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec AnnotationPrecision)

instance Validity AnnotationPrecision

instance HasCodec AnnotationPrecision where
  codec =
    named "AnnotationPrecision" $
      dimapCodec fromEither toEither $
        disjointEitherCodec
          (stringConstCodec ((PrecisionFile, "file") :| [(PrecisionDecl, "decl")]))
          (object "PrecisionStatement" (requiredField "statement" "the statement it covers"))
    where
      fromEither = either id PrecisionStatement
      toEither = \case
        PrecisionStatement s -> Right s
        other -> Left other

-- | Two constructors rather than a magic string, so the adoption-debt
-- meta-check is a pattern match.
data Reason
  = ReasonAdoption
  | ReasonGiven !NonEmptyText
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Reason)

instance Validity Reason

-- | Fixed, so the adoption-debt meta-check is a pattern match rather than a
-- string comparison scattered around.
adoptionReason :: NonEmptyText
adoptionReason = NonEmptyText "pre-existing at adoption"

adoptionReasonText :: Text
adoptionReasonText = nonEmptyTextText adoptionReason

-- | A reason is its text. The distinction the two constructors draw is which
-- text it is, so nothing is gained by writing that distinction down twice.
instance HasCodec Reason where
  codec = named "Reason" (dimapCodec fromText toText codec)
    where
      fromText t = if t == adoptionReason then ReasonAdoption else ReasonGiven t
      toText = \case
        ReasonAdoption -> adoptionReason
        ReasonGiven t -> t

data AnnotationFact = AnnotationFact
  { annotationFactRule :: !RuleId,
    annotationFactScope :: !ScopeKey,
    annotationFactPrecision :: !AnnotationPrecision,
    annotationFactReason :: !Reason,
    annotationFactSpan :: !Span
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec AnnotationFact)

instance Validity AnnotationFact

instance HasCodec AnnotationFact where
  codec =
    object "AnnotationFact" $
      AnnotationFact
        <$> requiredField "rule" "the rule it suppresses" .= annotationFactRule
        <*> requiredField "scope" "what it covers" .= annotationFactScope
        <*> requiredField "precision" "how precisely it is placed" .= annotationFactPrecision
        <*> requiredField "reason" "why" .= annotationFactReason
        <*> requiredField "span" "where the annotation itself is" .= annotationFactSpan

-- | A comment that meant to be a suppression and is not one. Carried in the
-- facts rather than raised at extraction time, because the project layer has
-- to see it too, and because a suppression that silently suppresses nothing is
-- the failure this whole mechanism exists to prevent.
data AnnotationProblem = AnnotationProblem
  { annotationProblemSpan :: !Span,
    annotationProblemMessage :: !Text
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec AnnotationProblem)

instance Validity AnnotationProblem

instance HasCodec AnnotationProblem where
  codec =
    object "AnnotationProblem" $
      AnnotationProblem
        <$> requiredField "span" "where the annotation is" .= annotationProblemSpan
        <*> requiredField "message" "what is wrong with it" .= annotationProblemMessage

data TypeAppFact = TypeAppFact
  { typeAppFactFunction :: !Text,
    typeAppFactHead :: !TypeHead,
    typeAppFactSpan :: !Span
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec TypeAppFact)

instance Validity TypeAppFact

instance HasCodec TypeAppFact where
  codec =
    object "TypeAppFact" $
      TypeAppFact
        <$> requiredField "function" "the function being applied" .= typeAppFactFunction
        <*> requiredField "head" "the head type constructor applied to it" .= typeAppFactHead
        <*> requiredField "span" "where the application is" .= typeAppFactSpan

-- | A parser cannot see what Template Haskell generates, so a module that uses
-- it records the fact, and the rules that care put the module to the compiler
-- rather than concluding that what they cannot see is not there.
--
-- Which of the two forms it is, because they hide different amounts. A splice
-- runs arbitrary code at compile time, and what comes back appears nowhere in
-- the file. A quasiquote expands one body, which is in the file, through a
-- quoter named beside it. A module doing both records the splice, which is the
-- weaker guarantee of the two.
data TemplateHaskellUse
  = NoTemplateHaskell
  | UsesQuasiQuotes
  | UsesSplices
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec TemplateHaskellUse)

instance Validity TemplateHaskellUse

instance HasCodec TemplateHaskellUse where
  codec =
    named "TemplateHaskellUse" $
      stringConstCodec
        ( (NoTemplateHaskell, "no")
            :| [(UsesQuasiQuotes, "quasiquotes"), (UsesSplices, "splices")]
        )

-- | Which module this is, in which component, which is what a scope names.
moduleContextRef :: ModuleContext -> ModuleRef
moduleContextRef ctx =
  ModuleRef
    { moduleRefComponent = moduleContextComponentName ctx,
      moduleRefModule = moduleContextModule ctx
    }

-- | Everything the parser saw about one module.
--
-- Never serialised, and that is the point: a rule that reads one runs in the
-- process that produced it, so a fact it turns straight into a finding has no
-- reason to be written down. What does have a reason is what a rule carries,
-- and each rule says what that is.
data ModuleContext = ModuleContext
  { moduleContextModule :: !ModuleKey,
    moduleContextPath :: !RelPath,
    moduleContextComponent :: !ComponentKind,
    -- | Which component, by name, so that two modules GHC both calls Main are
    -- two modules here as well.
    moduleContextComponentName :: !ComponentName,
    moduleContextInstances :: ![InstanceFact],
    moduleContextComments :: ![CommentFact],
    moduleContextAnnotations :: ![AnnotationFact],
    moduleContextAnnotationProblems :: ![AnnotationProblem],
    moduleContextTypeApps :: ![TypeAppFact],
    moduleContextTemplateHaskell :: !TemplateHaskellUse,
    moduleContextOutcome :: !ParseOutcome
  }
  deriving stock (Show, Eq, Generic)

instance Validity ModuleContext

data PackageRole
  = RoleMain
  | RoleGen
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec PackageRole)

instance Validity PackageRole

instance HasCodec PackageRole where
  codec =
    named "PackageRole" $
      stringConstCodec ((RoleMain, "main") :| [(RoleGen, "gen")])

newtype FormatVersion = FormatVersion {formatVersionInt :: Int}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec FormatVersion)

instance Validity FormatVersion

instance HasCodec FormatVersion where
  codec = named "FormatVersion" (dimapCodec FormatVersion formatVersionInt codec)

currentFormatVersion :: FormatVersion
currentFormatVersion = FormatVersion 3

newtype ToolVersion = ToolVersion {toolVersionText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ToolVersion)

instance Validity ToolVersion

instance HasCodec ToolVersion where
  codec = named "ToolVersion" (dimapCodec ToolVersion toolVersionText codec)

currentToolVersion :: ToolVersion
currentToolVersion = ToolVersion "0.0.0"

-- | Where a test for some package lives, and where it would live if it lived
-- anywhere: both carry the name, because a package with nowhere to put its
-- tests is not a package nothing can be said about. It is a package whose
-- obligations are all unmet, and saying which package is missing is most of
-- what the reader needs.
data GenPackage
  = NoGenPackage !PackageName
  | GenPackage !PackageName
  deriving stock (Show, Eq, Generic)

instance Validity GenPackage

-- | The enum-shaped envelope types go to the database as the spelling they
-- already have, rather than through Show and Read, so a stored row stays
-- readable and a renamed constructor cannot silently change what was written.
instance PersistField ComponentKind where
  toPersistValue = toPersistValue . componentKindText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a component kind") Right (parseComponentKind t)

instance PersistFieldSql ComponentKind where
  sqlType _ = SqlString

instance PersistField PackageRole where
  toPersistValue = toPersistValue . packageRoleText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a package role") Right (parsePackageRole t)

instance PersistFieldSql PackageRole where
  sqlType _ = SqlString

instance PersistField TemplateHaskellUse where
  toPersistValue = toPersistValue . templateHaskellUseText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a Template Haskell use") Right (parseTemplateHaskellUse t)

instance PersistFieldSql TemplateHaskellUse where
  sqlType _ = SqlString

-- | Both of these have a shape rather than a spelling, and nothing queries into
-- one, so they are stored whole through the codec they already carry.
instance PersistField ParseOutcome where
  toPersistValue = toPersistValue . TE.decodeUtf8 . LB.toStrict . JSON.encode . toJSONViaCodec
  fromPersistValue = fromPersistValueViaCodec

instance PersistFieldSql ParseOutcome where
  sqlType _ = SqlString

instance PersistField AnnotationFact where
  toPersistValue = toPersistValue . TE.decodeUtf8 . LB.toStrict . JSON.encode . toJSONViaCodec
  fromPersistValue = fromPersistValueViaCodec

instance PersistFieldSql AnnotationFact where
  sqlType _ = SqlString

fromPersistValueViaCodec :: (HasCodec a) => PersistValue -> Either Text a
fromPersistValueViaCodec v = do
  t <- fromPersistValue v
  case JSON.eitherDecode (LB.fromStrict (TE.encodeUtf8 t)) of
    Left err -> Left (T.pack err)
    Right value -> first T.pack (JSON.parseEither parseJSONViaCodec value)

componentKindText :: ComponentKind -> Text
componentKindText = \case
  ComponentLib -> "lib"
  ComponentApp -> "app"
  ComponentTest -> "test"
  ComponentBench -> "bench"

-- | What @--component@ accepts as well as what a row stores, so the spellings a
-- person can type are the spellings the store uses and there is one table of
-- them rather than two.
parseComponentKind :: Text -> Maybe ComponentKind
parseComponentKind t = lookup t [(componentKindText k, k) | k <- [minBound .. maxBound]]

packageRoleText :: PackageRole -> Text
packageRoleText = \case
  RoleMain -> "main"
  RoleGen -> "gen"

parsePackageRole :: Text -> Maybe PackageRole
parsePackageRole t = lookup t [(packageRoleText r, r) | r <- [minBound .. maxBound]]

templateHaskellUseText :: TemplateHaskellUse -> Text
templateHaskellUseText = \case
  NoTemplateHaskell -> "no"
  UsesQuasiQuotes -> "quasiquotes"
  UsesSplices -> "splices"

parseTemplateHaskellUse :: Text -> Maybe TemplateHaskellUse
parseTemplateHaskellUse t =
  lookup t [(templateHaskellUseText u, u) | u <- [minBound .. maxBound]]
