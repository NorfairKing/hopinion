{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The types. Everything else in hopinion is a function between them.
--
-- These cross a process boundary between the package layer and the project
-- layer, so they carry codecs and a version stamp. Both producer and consumer
-- are the same binary within one evaluation, so the version fields exist to
-- turn a mismatch into a loud failure rather than to read old facts.
module Hopinion.Facts
  ( RelPath (..),
    relPathText,
    parseRelPath,
    ModuleKey (..),
    DeclName (..),
    PackageName (..),
    TypeHead (..),
    NonEmptyText,
    nonEmptyText,
    nonEmptyTextText,
    Position (..),
    Span (..),
    spanContains,
    wholeFileSpan,
    ScopeKey (..),
    scopeKeyModule,
    ComponentKind (..),
    ParseOutcome (..),
    DeclKind (..),
    DeclFact (..),
    InstanceOrigin (..),
    InstanceFact (..),
    CommentStyle (..),
    Attachment (..),
    CommentFact (..),
    AnnotationPrecision (..),
    Reason (..),
    adoptionReason,
    adoptionReasonText,
    AnnotationFact (..),
    AnnotationProblem (..),
    TypeAppFact (..),
    TemplateHaskellUse (..),
    ModuleContext (..),
    EncodedFact (..),
    encodeFact,
    decodeFact,
    ModuleFacts (..),
    PackageRole (..),
    PackageFacts (..),
    GenPackage (..),
    PackagePair (..),
    FormatVersion (..),
    currentFormatVersion,
    ToolVersion (..),
    currentToolVersion,
    componentKindText,
    parseComponentKind,
    packageRoleText,
    parsePackageRole,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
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
import Hopinion.Rule.Id
import Path (File, Path, Rel, parseRelFile, toFilePath)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData)
import Web.PathPieces (PathPiece)

-- | A file, always inside the repository under analysis, never absolute and
-- never a directory.
--
-- Typed rather than textual because every path in a fact is joined out of two
-- halves, and doing that with strings produced things like @hopinion/.@ that
-- name nothing and render as nothing. A package directory can no longer be
-- passed where a file is wanted, which is the mistake that produced it.
newtype RelPath = RelPath {relPathFile :: Path Rel File}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RelPath)

instance Validity RelPath

relPathText :: RelPath -> Text
relPathText = T.pack . toFilePath . relPathFile

parseRelPath :: Text -> Maybe RelPath
parseRelPath t = RelPath <$> parseRelFile (T.unpack t)

-- A path is stored as the text it renders to, and read back through the same
-- parser every other path goes through, so a row that is not a relative file
-- path fails at the boundary rather than inside a rule.
instance PersistField RelPath where
  toPersistValue = toPersistValue . relPathText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a repository-relative file path") Right (parseRelPath t)

instance PersistFieldSql RelPath where
  sqlType _ = SqlString

instance HasCodec RelPath where
  codec =
    named "RelPath" $
      bimapCodec
        (maybe (Left "not a repository-relative file path") Right . parseRelPath)
        relPathText
        codec

newtype ModuleKey = ModuleKey {moduleKeyText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql, PathPiece, ToHttpApiData, FromHttpApiData)
  deriving (FromJSON, ToJSON) via (Autodocodec ModuleKey)

instance Validity ModuleKey

instance HasCodec ModuleKey where
  codec = named "ModuleKey" (dimapCodec ModuleKey moduleKeyText codec)

newtype DeclName = DeclName {declNameText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql, PathPiece, ToHttpApiData, FromHttpApiData)
  deriving (FromJSON, ToJSON) via (Autodocodec DeclName)

instance Validity DeclName

instance HasCodec DeclName where
  codec = named "DeclName" (dimapCodec DeclName declNameText codec)

newtype PackageName = PackageName {packageNameText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql, PathPiece, ToHttpApiData, FromHttpApiData)
  deriving (FromJSON, ToJSON) via (Autodocodec PackageName)

instance Validity PackageName

instance HasCodec PackageName where
  codec = named "PackageName" (dimapCodec PackageName packageNameText codec)

-- | The head type constructor, applied arguments dropped. Matching on the head
-- answers "is this type tested at all" rather than "is this instantiation
-- tested", which is the question the obligation engine wants.
newtype TypeHead = TypeHead {typeHeadText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql, PathPiece, ToHttpApiData, FromHttpApiData)
  deriving (FromJSON, ToJSON) via (Autodocodec TypeHead)

instance Validity TypeHead

instance HasCodec TypeHead where
  codec = named "TypeHead" (dimapCodec TypeHead typeHeadText codec)

-- | A suppression with no reason is a config exception with extra steps, so the
-- mandatory reason is unrepresentable to violate rather than checked at runtime.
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

data Position = Position
  { positionLine :: !Int,
    positionCol :: !Int
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Position)

instance Validity Position

instance HasCodec Position where
  codec =
    object "Position" $
      Position
        <$> requiredField "line" "one-based line" .= positionLine
        <*> requiredField "col" "one-based column" .= positionCol

-- | A range in one file.
--
-- The file is on the span rather than on each end. Both ends are always in the
-- same file, so carrying it twice made a disagreement between them
-- representable without making it mean anything, and it was most of what the
-- fact files weighed: a package's facts were larger than the source they
-- summarise, and over a third of that was one path written out again and again.
data Span = Span
  { spanFile :: !RelPath,
    spanStart :: !Position,
    spanEnd :: !Position
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Span)

instance Validity Span

instance HasCodec Span where
  codec =
    object "Span" $
      Span
        <$> requiredField "file" "repo-relative path" .= spanFile
        <*> requiredField "start" "inclusive start" .= spanStart
        <*> requiredField "end" "exclusive end" .= spanEnd

-- | One span inside another, in the same file.
spanContains :: Span -> Span -> Bool
spanContains outer inner =
  spanFile outer == spanFile inner
    && spanStart outer <= spanStart inner
    && spanEnd inner <= spanEnd outer

-- | A whole file, for a finding whose subject is the file rather than anything
-- in it.
wholeFileSpan :: RelPath -> Span
wholeFileSpan rp =
  let start = Position {positionLine = 1, positionCol = 1}
   in Span {spanFile = rp, spanStart = start, spanEnd = start}

-- | Coarse and portable across the fact boundary. Deliberately no
-- statement-level variant: a portable statement address would have to be an
-- index path into a syntax tree, which breaks under editing.
data ScopeKey
  = ScopeOfFile !ModuleKey
  | ScopeOfDecl !ModuleKey !DeclName
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ScopeKey)

instance Validity ScopeKey

scopeKeyModule :: ScopeKey -> ModuleKey
scopeKeyModule = \case
  ScopeOfFile m -> m
  ScopeOfDecl m _ -> m

instance HasCodec ScopeKey where
  codec =
    named "ScopeKey" $
      object "ScopeKey" $
        bimapCodec
          (\(m, mDecl) -> Right (maybe (ScopeOfFile m) (ScopeOfDecl m) mDecl))
          ( \case
              ScopeOfFile m -> (m, Nothing)
              ScopeOfDecl m d -> (m, Just d)
          )
          ( (,)
              <$> requiredField "module" "the module the scope is in" .= fst
              <*> optionalField "decl" "the declaration, absent for a whole file" .= snd
          )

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

data DeclKind
  = DeclValue
  | DeclSignature
  | DeclData
  | DeclNewtype
  | DeclTypeSynonym
  | DeclClass
  | DeclInstance
  | DeclPattern
  | DeclForeign
  | DeclOther
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec DeclKind)

instance Validity DeclKind

instance HasCodec DeclKind where
  codec =
    named "DeclKind" $
      stringConstCodec
        ( (DeclValue, "value")
            :| [ (DeclSignature, "signature"),
                 (DeclData, "data"),
                 (DeclNewtype, "newtype"),
                 (DeclTypeSynonym, "type-synonym"),
                 (DeclClass, "class"),
                 (DeclInstance, "instance"),
                 (DeclPattern, "pattern"),
                 (DeclForeign, "foreign"),
                 (DeclOther, "other")
               ]
        )

data DeclFact = DeclFact
  { declFactName :: !DeclName,
    declFactKind :: !DeclKind,
    declFactSpan :: !Span
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec DeclFact)

instance Validity DeclFact

instance HasCodec DeclFact where
  codec =
    object "DeclFact" $
      DeclFact
        <$> requiredField "name" "the declaration's name" .= declFactName
        <*> requiredField "kind" "what sort of declaration it is" .= declFactKind
        <*> requiredField "span" "where it is" .= declFactSpan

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

data CommentStyle
  = StyleLine
  | StyleBlock
  | StyleHaddockNext
  | StyleHaddockPrev
  | StyleHaddockNamed
  | StylePragma
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec CommentStyle)

instance Validity CommentStyle

instance HasCodec CommentStyle where
  codec =
    named "CommentStyle" $
      stringConstCodec
        ( (StyleLine, "line")
            :| [ (StyleBlock, "block"),
                 (StyleHaddockNext, "haddock-next"),
                 (StyleHaddockPrev, "haddock-prev"),
                 (StyleHaddockNamed, "haddock-named"),
                 (StylePragma, "pragma")
               ]
        )

-- | 'Unattached' is a real outcome and not a failure: an unattached comment is
-- ignored by every rule that needs a subject, and an unattached annotation is
-- an error.
--
-- 'AttachedToStatement' carries the enclosing declaration as well as the
-- statement's span, because the portable scope key is only as fine as a
-- declaration and would otherwise not be recoverable for a comment inside one.
data Attachment
  = AttachedToDecl !DeclName
  | AttachedToStatement !DeclName !Span
  | AttachedToFile
  | AttachedToExportList
  | Unattached
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Attachment)

instance Validity Attachment

-- | A string for the three that are only themselves, an object for the two
-- that carry what they are about. The two shapes cannot be confused, which is
-- what makes the choice disjoint.
instance HasCodec Attachment where
  codec =
    named "Attachment" $
      dimapCodec fromEither toEither $
        disjointEitherCodec
          ( stringConstCodec
              ( (AttachedToFile, "file")
                  :| [(AttachedToExportList, "export-list"), (Unattached, "unattached")]
              )
          )
          ( object "AttachedTo" $
              (,)
                <$> requiredField "decl" "the declaration it is about" .= fst
                <*> optionalField "statement" "the statement it is about, when it is one" .= snd
          )
    where
      fromEither = either id (\(d, mSpan) -> maybe (AttachedToDecl d) (AttachedToStatement d) mSpan)
      toEither = \case
        AttachedToDecl d -> Right (d, Nothing)
        AttachedToStatement d s -> Right (d, Just s)
        other -> Left other

data CommentFact = CommentFact
  { commentFactSpan :: !Span,
    commentFactStyle :: !CommentStyle,
    commentFactText :: !Text,
    commentFactAttachment :: !Attachment
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec CommentFact)

instance Validity CommentFact

instance HasCodec CommentFact where
  codec =
    object "CommentFact" $
      CommentFact
        <$> requiredField "span" "where the comment block is" .= commentFactSpan
        <*> requiredField "style" "what sort of comment it is" .= commentFactStyle
        <*> requiredField "text" "the block's text, comment markers stripped" .= commentFactText
        <*> requiredField "attachment" "what it is about" .= commentFactAttachment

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

-- | A parser cannot see the instances Template Haskell generates, so a module
-- that splices records the fact and the obligation engine abstains for it
-- rather than concluding the instance set is empty.
data TemplateHaskellUse
  = NoTemplateHaskell
  | UsesTemplateHaskell
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec TemplateHaskellUse)

instance Validity TemplateHaskellUse

instance HasCodec TemplateHaskellUse where
  codec =
    named "TemplateHaskellUse" $
      stringConstCodec ((NoTemplateHaskell, "no") :| [(UsesTemplateHaskell, "yes")])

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
    moduleContextExtensions :: !(Set Text),
    -- | Source order, and that order is data rather than incidental.
    moduleContextDecls :: ![DeclFact],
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
currentFormatVersion = FormatVersion 1

newtype ToolVersion = ToolVersion {toolVersionText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ToolVersion)

instance Validity ToolVersion

instance HasCodec ToolVersion where
  codec = named "ToolVersion" (dimapCodec ToolVersion toolVersionText codec)

currentToolVersion :: ToolVersion
currentToolVersion = ToolVersion "0.0.0"

-- | One rule's facts, encoded.
--
-- The envelope carries these without knowing what is in them, and the rule that
-- wrote one is the only thing that reads it. That is what keeps the fact type
-- out of the envelope: a rule owns its own, and nothing between the two ends
-- has to name it.
newtype EncodedFact = EncodedFact {encodedFactValue :: JSON.Value}
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec EncodedFact)

instance Validity EncodedFact

instance HasCodec EncodedFact where
  codec = named "EncodedFact" (dimapCodec EncodedFact encodedFactValue valueCodec)

encodeFact :: (HasCodec a) => a -> EncodedFact
encodeFact = EncodedFact . toJSONViaCodec

decodeFact :: (HasCodec a) => EncodedFact -> Either Text a
decodeFact (EncodedFact v) = first T.pack (JSON.parseEither parseJSONViaCodec v)

-- | What one module is to a rule that can see more than one module.
--
-- The envelope is fixed: which module, where, and which component. What is
-- inside is not, because what is worth carrying is a question each rule answers
-- for itself, and a rule that answers "nothing" carries nothing.
data ModuleFacts = ModuleFacts
  { moduleFactsModule :: !ModuleKey,
    moduleFactsPath :: !RelPath,
    moduleFactsComponent :: !ComponentKind,
    -- | Kept in the envelope rather than in a rule, because the project layer
    -- treats an unread module as an error whatever rules exist.
    moduleFactsOutcome :: !ParseOutcome,
    -- | Also the envelope's, because judging a suppression is not a rule's job:
    -- every level judges the ones naming its own rules.
    moduleFactsAnnotations :: ![AnnotationFact],
    -- | One entry per rule that carries anything, encoded by that rule.
    moduleFactsCarried :: !(Map RuleId EncodedFact)
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ModuleFacts)

instance Validity ModuleFacts

instance HasCodec ModuleFacts where
  codec =
    object "ModuleFacts" $
      ModuleFacts
        <$> requiredField "module" "the module name" .= moduleFactsModule
        <*> requiredField "path" "repo-relative source path" .= moduleFactsPath
        <*> requiredField "component" "which cabal component it belongs to" .= moduleFactsComponent
        <*> requiredField "outcome" "whether the module could be read" .= moduleFactsOutcome
        <*> optionalFieldWithOmittedDefault "annotations" [] "every suppression, whatever level it names" .= moduleFactsAnnotations
        <*> optionalFieldWithOmittedDefault "carried" M.empty "what each rule chose to carry" .= moduleFactsCarried

data PackageFacts = PackageFacts
  { packageFactsFormat :: !FormatVersion,
    packageFactsTool :: !ToolVersion,
    packageFactsName :: !PackageName,
    packageFactsRole :: !PackageRole,
    -- | The cabal file, which is a real file to point a reader at where the
    -- directory it sits in is not.
    packageFactsCabal :: !RelPath,
    -- | What the cabal file says the package contains. The project layer
    -- asserts the facts cover exactly this, so a silently smaller fact file is
    -- a loud failure.
    packageFactsExpectedModules :: ![ModuleKey],
    packageFactsModules :: ![ModuleFacts]
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec PackageFacts)

instance Validity PackageFacts

instance HasCodec PackageFacts where
  codec =
    object "PackageFacts" $
      PackageFacts
        <$> requiredField "format-version" "the fact format version" .= packageFactsFormat
        <*> requiredField "tool-version" "the tool that produced these" .= packageFactsTool
        <*> requiredField "name" "the package name" .= packageFactsName
        <*> requiredField "role" "whether this is a gen package" .= packageFactsRole
        <*> requiredField "cabal" "repo-relative path of the package's cabal file" .= packageFactsCabal
        <*> requiredField "expected-modules" "the module list the cabal file declares" .= packageFactsExpectedModules
        <*> requiredField "modules" "what each module carried" .= packageFactsModules

-- | A package with no gen package is a case the pairing type represents rather
-- than silently drops.
data GenPackage
  = NoGenPackage
  | GenPackage !PackageName
  deriving stock (Show, Eq, Generic)

instance Validity GenPackage

data PackagePair = PackagePair
  { packagePairMain :: !PackageName,
    packagePairGen :: !GenPackage
  }
  deriving stock (Show, Eq, Generic)

instance Validity PackagePair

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

parseComponentKind :: Text -> Maybe ComponentKind
parseComponentKind t =
  lookup t [(componentKindText k, k) | k <- [ComponentLib, ComponentApp, ComponentTest, ComponentBench]]

packageRoleText :: PackageRole -> Text
packageRoleText = \case
  RoleMain -> "main"
  RoleGen -> "gen"

parsePackageRole :: Text -> Maybe PackageRole
parsePackageRole t = lookup t [(packageRoleText r, r) | r <- [RoleMain, RoleGen]]
