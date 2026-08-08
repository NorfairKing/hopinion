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
    noResult,
    findingsResult,
    Rule (..),
    RuleImpl (..),
    scopeOfComment,
    moduleSpan,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Facts
import Hopinion.Index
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
            :| [ (AbstainedNoGenPackage, "no-gen-package"),
                 (AbstainedUnparsedModule, "unparsed-module"),
                 (AbstainedPreprocessedModule, "preprocessed-module")
               ]
        )

abstentionReasonText :: AbstentionReason -> Text
abstentionReasonText = \case
  AbstainedTemplateHaskell -> "the module splices, so its instance set is not knowable from the source"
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

data RuleImpl
  = ImplModule (ModuleFacts -> CheckResult)
  | ImplPackage (PackageFacts -> CheckResult)
  | ImplProject (ProjectIndex -> CheckResult)

-- | Every rule owns its own metadata, so there is no central table of levels,
-- classes or guide references to edit when a rule is added.
data Rule = Rule
  { ruleId :: !RuleId,
    ruleLevel :: !Level,
    ruleClass :: !Class,
    ruleGuide :: !GuideRef,
    ruleText :: !Text,
    ruleImpl :: !RuleImpl
  }

-- | The scope an annotation about this comment would have to name. A comment
-- inside a declaration is about that declaration as far as the portable scope
-- key is concerned; statement precision is recovered from the span.
scopeOfComment :: ModuleKey -> CommentFact -> ScopeKey
scopeOfComment mk cf =
  case commentFactAttachment cf of
    AttachedToDecl d -> ScopeOfDecl mk d
    AttachedToStatement d _ -> ScopeOfDecl mk d
    AttachedToFile -> ScopeOfFile mk
    AttachedToExportList -> ScopeOfFile mk
    Unattached -> ScopeOfFile mk

-- | A span standing for a whole module, for findings and abstentions whose
-- subject is the module rather than anything inside it.
moduleSpan :: ModuleFacts -> Span
moduleSpan mf =
  wholeFileSpan (moduleFactsPath mf)
