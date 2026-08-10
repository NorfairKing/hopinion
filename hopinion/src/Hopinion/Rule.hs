{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a rule is, and what running one produces.
--
-- Checks are values in a registry rather than instances of a class: no generic
-- code is polymorphic in a check type, so a record of functions is the right
-- encoding.
module Hopinion.Rule
  ( Finding (..),
    AbstentionReason (..),
    abstentionReasonText,
    Abstention (..),
    CheckResult (..),
    ModuleCheck (..),
    moduleCheckFindings,
    moduleCheckNeedsCompiler,
    PackageCheck (..),
    ProjectCheck (..),
    Carry,
    Query,
    ruleLevel,
    ruleMigrations,
    carryOf,
    noResult,
    findingsResult,
    Rule (..),
    RuleImpl (..),
    scopeOfComment,
    moduleSpan,
  )
where

import Autodocodec
import Control.Monad.Logger (NoLoggingT)
import Control.Monad.Trans.Resource (ResourceT)
import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Validity
import Database.Persist.Sql (Migration, SqlPersistT)
import GHC.Generics (Generic)
import Hopinion.Compiled (CompiledModules)
import Hopinion.Facts
import Hopinion.Rule.Id

data Finding = Finding
  { findingRule :: !RuleId,
    -- | Coarse, and portable across the fact boundary.
    findingScope :: !ScopeKey,
    -- | Precise, for the report and for statement-level annotation matching.
    findingSpan :: !Span,
    findingMessage :: !Text
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Finding)

instance Validity Finding

instance HasCodec Finding where
  codec =
    object "Finding" $
      Finding
        <$> requiredField "rule" "the rule that produced it" .= findingRule
        <*> requiredField "scope" "what it is about, portably" .= findingScope
        <*> requiredField "span" "where it is" .= findingSpan
        <*> requiredField "message" "what is wrong" .= findingMessage

data AbstentionReason
  = AbstainedTemplateHaskell
  | AbstainedSplicingTestSuite
  | AbstainedNoGenPackage
  | AbstainedUnparsedModule
  | AbstainedPreprocessedModule
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec AbstentionReason)

instance Validity AbstentionReason

instance HasCodec AbstentionReason where
  codec =
    named "AbstentionReason" $
      stringConstCodec
        ( (AbstainedTemplateHaskell, "template-haskell")
            :| [ (AbstainedSplicingTestSuite, "splicing-test-suite"),
                 (AbstainedNoGenPackage, "no-gen-package"),
                 (AbstainedUnparsedModule, "unparsed-module"),
                 (AbstainedPreprocessedModule, "preprocessed-module")
               ]
        )

abstentionReasonText :: AbstentionReason -> Text
abstentionReasonText = \case
  AbstainedTemplateHaskell -> "the module generates code, so its instance set is not knowable from the source"
  AbstainedSplicingTestSuite -> "the test suite that would satisfy this splices, so the calls it makes are not knowable from the source"
  AbstainedNoGenPackage -> "the package has no gen package, so there is nowhere for the test to live"
  AbstainedUnparsedModule -> "the module did not parse"
  AbstainedPreprocessedModule -> "the module's source is a preprocessor input, so there is no Haskell to read"

-- | Abstentions are a first-class output rather than a log line: a silently
-- absent abstention looks exactly like compliance.
data Abstention = Abstention
  { abstentionRule :: !RuleId,
    abstentionSpan :: !Span,
    abstentionReason :: !AbstentionReason
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Abstention)

instance Validity Abstention

instance HasCodec Abstention where
  codec =
    object "Abstention" $
      Abstention
        <$> requiredField "rule" "the rule that abstained" .= abstentionRule
        <*> requiredField "span" "what it abstained about" .= abstentionSpan
        <*> requiredField "reason" "why it could not tell" .= abstentionReason

data CheckResult = CheckResult
  { checkResultFindings :: ![Finding],
    checkResultAbstentions :: ![Abstention]
  }
  deriving stock (Show, Eq, Generic)

instance Validity CheckResult

instance Semigroup CheckResult where
  a <> b =
    CheckResult
      { checkResultFindings = checkResultFindings a ++ checkResultFindings b,
        checkResultAbstentions = checkResultAbstentions a ++ checkResultAbstentions b
      }

instance Monoid CheckResult where
  mempty = noResult

noResult :: CheckResult
noResult = CheckResult {checkResultFindings = [], checkResultAbstentions = []}

findingsResult :: [Finding] -> CheckResult
findingsResult fs = CheckResult {checkResultFindings = fs, checkResultAbstentions = []}

-- | What a rule does, and where its findings come from.
--
-- A rule above the module level owns a table: the migration that creates it,
-- what it writes into it out of one module, and the query it answers with. The
-- envelope never learns what is in that table, which is why adding a rule adds
-- no case to anything here.
--
-- The constructor is also the level. There is no separate field to disagree
-- with it, and it is also the scope of what a build had to say: a module rule
-- sees its own module's, a package rule its package's, a project rule every
-- one. The envelope hands over the material and takes no view on what any of it
-- means, so a rule that cares about generated code decides for itself what to
-- make of it rather than being told by a fact computed on its behalf.
data RuleImpl
  = ModuleRule !ModuleCheck
  | PackageRule !PackageCheck
  | ProjectRule !ProjectCheck

-- | A rule that can only see one module at a time, and needs nothing else. It
-- carries nothing, because everything it reads has become a finding by the
-- time the module phase returns.
--
-- Which of the two it is says whether it needs what the compiler wrote down as
-- well as what the parser did, and saying it in the type is what lets the
-- module phase read a @.hie@ file only when some rule can actually look at one.
-- A rule cannot be wrong about this in silence: taking the argument is the only
-- way to have it.
--
-- Both stay pure. What is deferred is the reading, which the phase does before
-- it calls either.
data ModuleCheck
  = FromSource !(ModuleContext -> CheckResult)
  | FromSourceAndCompiler !(Maybe CompiledModule -> ModuleContext -> CheckResult)

-- | Whether a module rule needs a @.hie@ file read for the module it is about.
moduleCheckNeedsCompiler :: ModuleCheck -> Bool
moduleCheckNeedsCompiler = \case
  FromSource _ -> False
  FromSourceAndCompiler _ -> True

moduleCheckFindings :: ModuleCheck -> Maybe CompiledModule -> ModuleContext -> CheckResult
moduleCheckFindings mc compiled ctx = case mc of
  FromSource f -> f ctx
  FromSourceAndCompiler f -> f compiled ctx

data PackageCheck = PackageCheck
  { packageCheckMigration :: Migration,
    packageCheckCarry :: PackageName -> ModuleContext -> Carry,
    packageCheckFindings :: PackageName -> CompiledModules -> Query CheckResult
  }

data ProjectCheck = ProjectCheck
  { projectCheckMigration :: Migration,
    projectCheckCarry :: PackageName -> ModuleContext -> Carry,
    projectCheckFindings :: CompiledModules -> Query CheckResult
  }

-- | Writing to the store, and reading from it. Named so that a rule's signature
-- says which of the two it is doing without naming a backend.
type Carry = SqlPersistT (NoLoggingT (ResourceT IO)) ()

type Query a = SqlPersistT (NoLoggingT (ResourceT IO)) a

ruleLevel :: Rule -> Level
ruleLevel r = case ruleImpl r of
  ModuleRule _ -> LevelModule
  PackageRule _ -> LevelPackage
  ProjectRule _ -> LevelProject

-- | Every table a rule brought, so that a store is created with room for all of
-- them whether or not anything writes one.
ruleMigrations :: [Rule] -> [Migration]
ruleMigrations rules =
  [ m
  | r <- rules,
    m <- case ruleImpl r of
      ModuleRule _ -> []
      PackageRule c -> [packageCheckMigration c]
      ProjectRule c -> [projectCheckMigration c]
  ]

-- | What this rule writes out of one module, or nothing when it writes nothing.
carryOf :: Rule -> PackageName -> ModuleContext -> Carry
carryOf r pkg ctx = case ruleImpl r of
  ModuleRule _ -> pure ()
  PackageRule c -> packageCheckCarry c pkg ctx
  ProjectRule c -> projectCheckCarry c pkg ctx

-- | Every rule owns its own metadata, so there is no central table of levels,
-- classes or guide references to edit when a rule is added.
data Rule = Rule
  { ruleId :: !RuleId,
    ruleClass :: !Class,
    ruleGuide :: !GuideRef,
    ruleText :: !Text,
    ruleImpl :: !RuleImpl
  }

-- | The scope an annotation about this comment would have to name. A comment
-- inside a declaration is about that declaration as far as the portable scope
-- key is concerned; statement precision is recovered from the span.
scopeOfComment :: ModuleRef -> CommentFact -> ScopeKey
scopeOfComment mk cf =
  case commentFactAttachment cf of
    AttachedToDecl d -> ScopeOfDecl mk d
    AttachedToStatement d _ -> ScopeOfDecl mk d
    AttachedToFile -> ScopeOfFile mk
    AttachedToExportList -> ScopeOfFile mk
    Unattached -> ScopeOfFile mk

-- | A span standing for a whole module, for findings and abstentions whose
-- subject is the module rather than anything inside it.
moduleSpan :: ModuleContext -> Span
moduleSpan mf =
  wholeFileSpan (moduleContextPath mf)
