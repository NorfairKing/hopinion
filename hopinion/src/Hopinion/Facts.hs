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
module Hopinion.Facts
  ( RelPath (..),
    ModuleKey (..),
    DeclName (..),
    PackageName (..),
    TypeHead (..),
    NonEmptyText,
    nonEmptyText,
    nonEmptyTextText,
    Loc (..),
    Span (..),
    spanContains,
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
    AnnotationFact (..),
    AnnotationProblem (..),
    TypeAppFact (..),
    TemplateHaskellUse (..),
    ModuleFacts (..),
    PackageRole (..),
    PackageFacts (..),
    GenPackage (..),
    PackagePair (..),
    FormatVersion (..),
    currentFormatVersion,
    ToolVersion (..),
    currentToolVersion,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Hopinion.Rule.Id

newtype RelPath = RelPath {relPathText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RelPath)

instance Validity RelPath

instance HasCodec RelPath where
  codec = named "RelPath" (dimapCodec RelPath relPathText codec)

newtype ModuleKey = ModuleKey {moduleKeyText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ModuleKey)

instance Validity ModuleKey

instance HasCodec ModuleKey where
  codec = named "ModuleKey" (dimapCodec ModuleKey moduleKeyText codec)

newtype DeclName = DeclName {declNameText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec DeclName)

instance Validity DeclName

instance HasCodec DeclName where
  codec = named "DeclName" (dimapCodec DeclName declNameText codec)

newtype PackageName = PackageName {packageNameText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec PackageName)

instance Validity PackageName

instance HasCodec PackageName where
  codec = named "PackageName" (dimapCodec PackageName packageNameText codec)

-- | The head type constructor, applied arguments dropped. Matching on the head
-- answers "is this type tested at all" rather than "is this instantiation
-- tested", which is the question the obligation engine wants.
newtype TypeHead = TypeHead {typeHeadText :: Text}
  deriving stock (Show, Eq, Ord, Generic)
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

data Loc = Loc
  { locFile :: !RelPath,
    locLine :: !Int,
    locCol :: !Int
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Loc)

instance Validity Loc

instance HasCodec Loc where
  codec =
    object "Loc" $
      Loc
        <$> requiredField "file" "repo-relative path" .= locFile
        <*> requiredField "line" "one-based line" .= locLine
        <*> requiredField "col" "one-based column" .= locCol

data Span = Span
  { spanStart :: !Loc,
    spanEnd :: !Loc
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Span)

instance Validity Span

instance HasCodec Span where
  codec =
    object "Span" $
      Span
        <$> requiredField "start" "inclusive start" .= spanStart
        <*> requiredField "end" "exclusive end" .= spanEnd

-- | Containment ignores the file, since a caller only ever compares spans it
-- already knows to be in the same module.
spanContains :: Span -> Span -> Bool
spanContains outer inner =
  key (spanStart outer) <= key (spanStart inner)
    && key (spanEnd inner) <= key (spanEnd outer)
  where
    key :: Loc -> (Int, Int)
    key l = (locLine l, locCol l)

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
  | ParseFailed !Loc !Text
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec ParseOutcome)

instance Validity ParseOutcome

instance HasCodec ParseOutcome where
  codec =
    named "ParseOutcome" $
      object "ParseOutcome" $
        bimapCodec
          ( \(mLoc, mMsg) -> case (mLoc, mMsg) of
              (Nothing, Nothing) -> Right ParsedOk
              (Just l, Just m) -> Right (ParseFailed l m)
              _ -> Left "a parse failure needs both a location and a message"
          )
          ( \case
              ParsedOk -> (Nothing, Nothing)
              ParseFailed l m -> (Just l, Just m)
          )
          ( (,)
              <$> optionalField "error-loc" "where the parse failed" .= fst
              <*> optionalField "error-message" "why the parse failed" .= snd
          )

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
      object "InstanceOrigin" $
        bimapCodec
          ( \(kind, mVia) -> case (kind :: Text, mVia) of
              ("instance-decl", _) -> Right OriginInstanceDecl
              ("standalone-deriving", _) -> Right OriginStandaloneDeriving
              ("deriving-stock", _) -> Right OriginDerivingStock
              ("deriving-newtype", _) -> Right OriginDerivingNewtype
              ("deriving-anyclass", _) -> Right OriginDerivingAnyclass
              ("deriving-via", Just v) -> Right (OriginDerivingVia v)
              ("deriving-via", Nothing) -> Left "deriving-via without a representation type"
              ("deriving-unspecified", _) -> Right OriginDerivingUnspecified
              _ -> Left (unwords ["Unknown instance origin:", T.unpack kind])
          )
          ( \case
              OriginInstanceDecl -> ("instance-decl", Nothing)
              OriginStandaloneDeriving -> ("standalone-deriving", Nothing)
              OriginDerivingStock -> ("deriving-stock", Nothing)
              OriginDerivingNewtype -> ("deriving-newtype", Nothing)
              OriginDerivingAnyclass -> ("deriving-anyclass", Nothing)
              OriginDerivingVia v -> ("deriving-via", Just v)
              OriginDerivingUnspecified -> ("deriving-unspecified", Nothing)
          )
          ( (,)
              <$> requiredField "kind" "which syntactic form the instance arrived in" .= fst
              <*> optionalField "via" "the representation type of a via clause" .= snd
          )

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

instance HasCodec Attachment where
  codec =
    named "Attachment" $
      object "Attachment" $
        bimapCodec
          ( \(kind, mDecl, mSpan) -> case (kind :: Text, mDecl, mSpan) of
              ("decl", Just d, _) -> Right (AttachedToDecl d)
              ("decl", Nothing, _) -> Left "decl attachment without a declaration name"
              ("statement", Just d, Just s) -> Right (AttachedToStatement d s)
              ("statement", _, _) -> Left "statement attachment without a declaration and a span"
              ("file", _, _) -> Right AttachedToFile
              ("export-list", _, _) -> Right AttachedToExportList
              ("unattached", _, _) -> Right Unattached
              _ -> Left (unwords ["Unknown attachment:", T.unpack kind])
          )
          ( \case
              AttachedToDecl d -> ("decl", Just d, Nothing)
              AttachedToStatement d s -> ("statement", Just d, Just s)
              AttachedToFile -> ("file", Nothing, Nothing)
              AttachedToExportList -> ("export-list", Nothing, Nothing)
              Unattached -> ("unattached", Nothing, Nothing)
          )
          ( (,,)
              <$> requiredField "kind" "what the comment is about" .= (\(a, _, _) -> a)
              <*> optionalField "decl" "the declaration it is about" .= (\(_, b, _) -> b)
              <*> optionalField "statement" "the statement it is about" .= (\(_, _, c) -> c)
          )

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
      object "AnnotationPrecision" $
        bimapCodec
          ( \(kind, mSpan) -> case (kind :: Text, mSpan) of
              ("file", _) -> Right PrecisionFile
              ("decl", _) -> Right PrecisionDecl
              ("statement", Just s) -> Right (PrecisionStatement s)
              ("statement", Nothing) -> Left "statement precision without a span"
              _ -> Left (unwords ["Unknown annotation precision:", T.unpack kind])
          )
          ( \case
              PrecisionFile -> ("file", Nothing)
              PrecisionDecl -> ("decl", Nothing)
              PrecisionStatement s -> ("statement", Just s)
          )
          ( (,)
              <$> requiredField "kind" "how precisely the annotation is placed" .= fst
              <*> optionalField "statement" "the statement it covers" .= snd
          )

-- | Two constructors rather than a magic string, so the adoption-debt
-- meta-check is a pattern match.
data Reason
  = ReasonAdoption
  | ReasonGiven !NonEmptyText
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Reason)

instance Validity Reason

instance HasCodec Reason where
  codec =
    named "Reason" $
      object "Reason" $
        bimapCodec
          ( \(kind, mText) -> case (kind :: Text, mText) of
              ("adoption", _) -> Right ReasonAdoption
              ("given", Just t) -> Right (ReasonGiven t)
              ("given", Nothing) -> Left "a given reason with no text"
              _ -> Left (unwords ["Unknown suppression reason:", T.unpack kind])
          )
          ( \case
              ReasonAdoption -> ("adoption", Nothing)
              ReasonGiven t -> ("given", Just t)
          )
          ( (,)
              <$> requiredField "kind" "whether a person wrote this" .= fst
              <*> optionalField "text" "what they said" .= snd
          )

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

data ModuleFacts = ModuleFacts
  { moduleFactsModule :: !ModuleKey,
    moduleFactsPath :: !RelPath,
    moduleFactsComponent :: !ComponentKind,
    moduleFactsExtensions :: !(Set Text),
    -- | Source order, and that order is data rather than incidental.
    moduleFactsDecls :: ![DeclFact],
    moduleFactsInstances :: ![InstanceFact],
    moduleFactsComments :: ![CommentFact],
    moduleFactsAnnotations :: ![AnnotationFact],
    moduleFactsAnnotationProblems :: ![AnnotationProblem],
    moduleFactsTypeApps :: ![TypeAppFact],
    moduleFactsTemplateHaskell :: !TemplateHaskellUse,
    moduleFactsOutcome :: !ParseOutcome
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
        <*> requiredField "extensions" "the effective extension set" .= moduleFactsExtensions
        <*> requiredField "decls" "top-level declarations in source order" .= moduleFactsDecls
        <*> requiredField "instances" "every instance, in every syntactic form" .= moduleFactsInstances
        <*> requiredField "comments" "comment blocks with their attachment" .= moduleFactsComments
        <*> requiredField "annotations" "every suppression, whatever level it names" .= moduleFactsAnnotations
        <*> requiredField "annotation-problems" "comments that meant to be suppressions" .= moduleFactsAnnotationProblems
        <*> requiredField "type-apps" "visible type applications" .= moduleFactsTypeApps
        <*> requiredField "template-haskell" "whether the module splices" .= moduleFactsTemplateHaskell
        <*> requiredField "outcome" "whether the module parsed" .= moduleFactsOutcome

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

data PackageFacts = PackageFacts
  { packageFactsFormat :: !FormatVersion,
    packageFactsTool :: !ToolVersion,
    packageFactsName :: !PackageName,
    packageFactsRole :: !PackageRole,
    packageFactsDir :: !RelPath,
    -- | What the cabal file says the package contains. The project layer
    -- asserts the facts cover exactly this, so a silently smaller fact file is
    -- a loud failure.
    packageFactsExpectedModules :: ![ModuleKey],
    packageFactsModules :: ![ModuleFacts],
    -- | Suppressions written in files no component claims. Nobody judges
    -- those, so they can neither be used nor reported unused, which is the one
    -- way a suppression can outlive its reason without anything noticing.
    packageFactsStrayAnnotations :: ![AnnotationProblem]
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
        <*> requiredField "dir" "repo-relative package directory" .= packageFactsDir
        <*> requiredField "expected-modules" "the module list the cabal file declares" .= packageFactsExpectedModules
        <*> requiredField "modules" "the facts themselves" .= packageFactsModules
        <*> requiredField "stray-annotations" "suppressions in files no component claims" .= packageFactsStrayAnnotations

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
