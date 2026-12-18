{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What a rule is, and what running one produces.
--
-- Checks are values in a registry rather than instances of a class: no generic
-- code is polymorphic in a check type, so a record of functions is the right
-- encoding.
module Hopinion.Rule
  ( Finding (..),
    fixLines,
    RepositoryFinding (..),
    CheckResult (..),
    ModuleCheck (..),
    moduleCheckFindings,
    ModuleCarry (..),
    PackageCheck (..),
    ProjectCheck (..),
    RepositoryCheck (..),
    Carry,
    Query,
    ruleLevel,
    ruleMigrations,
    carryOf,
    noResult,
    findingsResult,
    Rule (..),
    RuleImpl (..),
    RuleSet,
    RuleUse (..),
    RuleSetError (..),
    renderRuleSetError,
    ruleSet,
    emptyRuleSet,
    ruleSetRules,
    ruleSetTurnedOff,
    ruleSetNodeTypes,
    useOf,
    ruleAndUse,
    ruleFor,
    ruleNamed,
    rulesAtLevel,
    withoutRules,
    scopeOfComment,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.Data (Data)
import Data.List (intercalate, sort)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Database.Persist.Sql (Migration)
import GHC.Generics (Generic)
import Hopinion.Comment
import Hopinion.Compiled (CompiledModules)
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression (NonEmptyText, nonEmptyText)
import Hopinion.Nodes (Nodes, nodesOf)
import Hopinion.Parse (ParsedModule)
import Hopinion.Repository (Repository)
import Hopinion.Rule.Id
import Hopinion.Store (Carry, Query)
import Text.Colour (Chunk, chunk, fore, red)
import Type.Reflection (SomeTypeRep, someTypeRep)

data Finding = Finding
  { findingRule :: !RuleId,
    -- | Coarse, and portable across the fact boundary.
    findingScope :: !ScopeKey,
    -- | Precise, for the report and for statement-level annotation matching.
    findingSpan :: !Span,
    -- | What was found here, and only that, named as precisely as the rule can
    -- name it: the instance's type, the binding's name, the package it is in.
    -- That precision is what tells two findings of one rule apart. What to do
    -- about it goes in 'findingFix', and saying it in both places says it
    -- twice.
    findingMessage :: !Text,
    -- | What to do about this finding in particular, for a rule that knows
    -- which of the cases its fix covers this one is, shown instead of the
    -- rule's fix.
    -- Nothing shows the rule's fix, which is also what @explain@ shows.
    findingFix :: !(Maybe NonEmptyText)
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
        <*> optionalField "fix" "what to do instead, where the rule says it for this finding in particular" .= findingFix

-- | A finding's own fix, written the way a rule's @fix.txt@ is: one sentence
-- per line.
-- No sentences is no fix of its own, which shows the rule's.
fixLines :: [String] -> Maybe NonEmptyText
fixLines sentences = nonEmptyText (T.pack (intercalate "\n" sentences))

-- | What a rule about the repository's files found, in one of them.
--
-- A type of its own rather than a 'Finding', because it is in no module: there
-- is no scope for a suppression to name, and nothing that could hold one.
-- A repository that decides against such a rule turns it off instead.
data RepositoryFinding = RepositoryFinding
  { repositoryFindingRule :: !RuleId,
    -- | Repository-relative, and the file a finding about one that is missing
    -- points at all the same.
    repositoryFindingSpan :: !Span,
    repositoryFindingMessage :: !Text
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RepositoryFinding)

instance Validity RepositoryFinding

instance HasCodec RepositoryFinding where
  codec =
    object "RepositoryFinding" $
      RepositoryFinding
        <$> requiredField "rule" "the rule that produced it" .= repositoryFindingRule
        <*> requiredField "span" "where it is" .= repositoryFindingSpan
        <*> requiredField "message" "what is wrong" .= repositoryFindingMessage

-- | What a rule has to say, which is what it found and nothing else.
--
-- There is no third answer. Every way a rule could fail to tell is either a
-- demand on the build, which fails the run, or a question narrowed until it is
-- answerable.
newtype CheckResult = CheckResult
  { unCheckResult :: [Finding]
  }
  deriving stock (Show, Eq, Generic)

instance Validity CheckResult

instance Semigroup CheckResult where
  a <> b =
    CheckResult
      { unCheckResult = unCheckResult a ++ unCheckResult b
      }

instance Monoid CheckResult where
  mempty = noResult

noResult :: CheckResult
noResult = CheckResult {unCheckResult = []}

findingsResult :: [Finding] -> CheckResult
findingsResult fs = CheckResult {unCheckResult = fs}

-- | What a rule does, and where its findings come from.
--
-- A rule above the module level owns a table: the migration, what it writes out
-- of one module, and the query it answers with. The envelope never learns what
-- is in that table, which is why adding a rule adds no case here.
--
-- The constructor is also the level, so nothing can disagree with it, and it is
-- the scope of what a build had to say. The envelope hands the material over
-- and takes no view on it, so a rule decides for itself what generated code
-- means rather than being told by a fact computed on its behalf.
data RuleImpl
  = RuleImplModule !ModuleCheck
  | RuleImplPackage !PackageCheck
  | RuleImplProject !ProjectCheck
  | RuleImplRepository !RepositoryCheck

-- | A rule that can only see one module at a time. It carries nothing, because
-- everything it reads has become a finding by the time the module phase
-- returns.
--
-- Pure, over the source alone, and only ever run over a module that parsed.
-- It is handed the parse as well as the facts, so a rule that needs something
-- no shared fact holds reads it off the parse tree itself, and the module is
-- still parsed once.
-- A module rule wanting what the compiler wrote down would take that as a
-- further argument; nothing does yet. Package and project rules are
-- unaffected, since those already run in IO.
data ModuleCheck where
  ModuleCheckFromSource :: !(ModuleContext -> ParsedModule -> CheckResult) -> ModuleCheck
  -- | A rule that looks for every node of one type, wherever it is in the
  -- module, is handed them rather than walking the tree for itself.
  -- One walk finds the nodes of every such rule at once; see
  -- "Hopinion.Nodes" for why that matters.
  ModuleCheckOverNodes :: (Data node) => !(ModuleContext -> ParsedModule -> [node] -> CheckResult) -> ModuleCheck

-- | What a check finds in one module, given the nodes one walk found for every
-- rule that asked.
moduleCheckFindings :: ModuleCheck -> ModuleContext -> ParsedModule -> Nodes -> CheckResult
moduleCheckFindings c ctx parsed nodes = case c of
  ModuleCheckFromSource f -> f ctx parsed
  ModuleCheckOverNodes f -> f ctx parsed (nodesOf nodes)

-- | What a rule above the module level writes out of one module.
--
-- The same two shapes as a 'ModuleCheck', for the same reason: a carry that
-- wants every node of one type is handed them from the walk every rule shares.
-- A carry that wants nodes of more than one type is a pair of carries.
data ModuleCarry where
  ModuleCarryFromContext :: !(PackageName -> ModuleContext -> Carry) -> ModuleCarry
  -- | Only ever run over a module that parsed, since that is the only kind
  -- with nodes, and it writes nothing about any other.
  ModuleCarryOverNodes :: (Data node) => !(PackageName -> ModuleContext -> ParsedModule -> [node] -> Carry) -> ModuleCarry
  -- | Both carries, for a rule that writes out of one module what nodes of
  -- more than one type hold.
  -- Each is handed its nodes from the same one walk.
  ModuleCarryBoth :: !ModuleCarry -> !ModuleCarry -> ModuleCarry

data PackageCheck = PackageCheck
  { packageCheckMigration :: !Migration,
    packageCheckCarry :: !ModuleCarry,
    packageCheckFindings :: !(PackageName -> CompiledModules -> Query CheckResult)
  }

data ProjectCheck = ProjectCheck
  { projectCheckMigration :: !Migration,
    projectCheckCarry :: !ModuleCarry,
    projectCheckFindings :: !(CompiledModules -> Query CheckResult)
  }

-- | A rule about the repository's files rather than its code, such as the
-- configuration of the tools the repository is checked with.
--
-- It is handed the repository to read files out of by path, and it writes and
-- reads no facts, because nothing it reads is in a module.
-- What it finds is a 'RepositoryFinding', which no suppression can reach.
newtype RepositoryCheck = RepositoryCheck
  { unRepositoryCheck :: Repository -> IO [RepositoryFinding]
  }

ruleLevel :: Rule -> Level
ruleLevel r = case ruleImpl r of
  RuleImplModule _ -> LevelModule
  RuleImplPackage _ -> LevelPackage
  RuleImplProject _ -> LevelProject
  RuleImplRepository _ -> LevelRepository

-- | Every table a rule brought, so that a store is created with room for all of
-- them whether or not anything writes one.
ruleMigrations :: [Rule] -> [Migration]
ruleMigrations rules =
  [ m
  | r <- rules,
    m <- case ruleImpl r of
      RuleImplModule _ -> []
      RuleImplPackage c -> [packageCheckMigration c]
      RuleImplProject c -> [projectCheckMigration c]
      RuleImplRepository _ -> []
  ]

-- | What this rule writes out of one module, or nothing when it writes nothing.
carryOf :: Rule -> PackageName -> ModuleContext -> Carry
carryOf r pkg ctx =
  let moduleCarryOf :: ModuleCarry -> Carry
      moduleCarryOf = \case
        ModuleCarryFromContext f -> f pkg ctx
        ModuleCarryOverNodes f -> case moduleContextSyntax ctx of
          ModuleSyntaxParsed parsed nodes -> f pkg ctx parsed (nodesOf nodes)
          ModuleSyntaxFailed _ _ -> pure ()
          ModuleSyntaxNotHaskellSource -> pure ()
        ModuleCarryBoth first second -> moduleCarryOf first >> moduleCarryOf second
   in case ruleImpl r of
        RuleImplModule _ -> pure ()
        RuleImplPackage c -> moduleCarryOf (packageCheckCarry c)
        RuleImplProject c -> moduleCarryOf (projectCheckCarry c)
        RuleImplRepository _ -> pure ()

-- | The types of node a rule asks to be handed, whatever level it is at.
ruleNodeTypes :: Rule -> [SomeTypeRep]
ruleNodeTypes r =
  let moduleCarryNodeTypes :: ModuleCarry -> [SomeTypeRep]
      moduleCarryNodeTypes = \case
        ModuleCarryFromContext _ -> []
        ModuleCarryOverNodes (_ :: PackageName -> ModuleContext -> ParsedModule -> [node] -> Carry) ->
          [someTypeRep (Proxy :: Proxy node)]
        ModuleCarryBoth first second -> moduleCarryNodeTypes first ++ moduleCarryNodeTypes second
   in case ruleImpl r of
        RuleImplModule c -> case c of
          ModuleCheckFromSource _ -> []
          ModuleCheckOverNodes (_ :: ModuleContext -> ParsedModule -> [node] -> CheckResult) ->
            [someTypeRep (Proxy :: Proxy node)]
        RuleImplPackage c -> moduleCarryNodeTypes (packageCheckCarry c)
        RuleImplProject c -> moduleCarryNodeTypes (projectCheckCarry c)
        RuleImplRepository _ -> []

-- | Every rule owns its own metadata, so there is no central table of levels,
-- classes or guide references to edit when a rule is added.
data Rule = Rule
  { ruleId :: !RuleId,
    -- | What the rule asks for, as one short line. A reader meets it beside
    -- the code it is about, with room for a line and no more.
    ruleText :: !Text,
    -- | Answers "why does this rule exist?", for a reader asking about the rule
    -- itself rather than about a finding.
    -- A rule whose argument a reader rejects is one they will suppress every
    -- time.
    -- It argues and stops there: what to write instead belongs in 'ruleFix'.
    ruleWhy :: !Text,
    -- | Answers "ok, so what do I do instead?", for a reader who has just met
    -- a finding.
    -- It has to be enough to act on without reading 'ruleWhy'.
    -- General to the rule rather than to any one finding, which is what the
    -- finding's own message is for.
    ruleFix :: !Text,
    ruleImpl :: !RuleImpl
  }

-- | Whether a rule in a set is one this run makes.
--
-- Carried beside the rule rather than kept as a second list, because a rule
-- turned off is still one this run knows: a suppression naming it is a
-- suppression to remove, where one naming nothing is a typo.
data RuleUse
  = RuleUseRuns
  | RuleUseTurnedOff
  deriving stock (Eq)

-- | One rule, and whether this run makes it.
data RuleEntry = RuleEntry
  { ruleEntryRule :: !Rule,
    ruleEntryUse :: !RuleUse
  }

-- | The rules a run is made of, in the order they were registered.
--
-- A value rather than a constant, so a repository can add rules of its own and
-- turn others off. It is also what makes the halves of a run agree: the set
-- that produced a report is the set that renders it and judges suppressions
-- against it.
--
-- One list rather than a @Map RuleId Rule@, tempting as that looks. A rule
-- carries its own id, so a map keyed on one has a state where key and rule
-- disagree, and building it from a list is where a duplicate id would be
-- silently resolved rather than loudly refused, which is what 'ruleSet' exists
-- to do. A lookup over a hundred rules does not need an index.
newtype RuleSet = RuleSet {unRuleSet :: [RuleEntry]}

-- | What can stop a list of rules from being a set, as what happened rather
-- than as the sentence about it.
--
-- Every one of these is a mistake in an executable rather than in a
-- repository's code: a rule writes its own id as a literal, and the ids to turn
-- off come from a file this tool refuses before it gets here. So none of them
-- reaches a report, and 'renderRuleSetError' is the only place any of them is
-- put into words.
data RuleSetError
  = RuleSetErrorIdsAreNotIds !(NonEmpty RuleId)
  | RuleSetErrorTwoRulesByOneId !(NonEmpty RuleId)
  | RuleSetErrorTurnedOffRulesDoNotExist !(NonEmpty RuleId)

renderRuleSetError :: RuleSetError -> [Chunk]
renderRuleSetError = \case
  RuleSetErrorIdsAreNotIds rids ->
    [ chunk "Rule ids must be alphanumeric PascalCase: ",
      fore red (chunk (listOf rids))
    ]
  RuleSetErrorTwoRulesByOneId rids ->
    [ chunk "Duplicate rule ids: ",
      fore red (chunk (listOf rids))
    ]
  RuleSetErrorTurnedOffRulesDoNotExist rids ->
    [ chunk "disabled-rules names unknown rules: ",
      fore red (chunk (listOf rids))
    ]
  where
    listOf = T.intercalate ", " . map unRuleId . NE.toList

-- | A set from the rules that are to run and the ids that are not.
--
-- Two ids the same is refused rather than resolved: an id is what a suppression
-- names, so a set with two rules by one name has two answers to what it means.
-- This is the whole of what enforces uniqueness now that ids are not an enum
-- the compiler can check.
--
-- Turning off an id nothing answers to is refused too: it is a typo in the one
-- place where a typo means the rule you meant is still running.
ruleSet :: [Rule] -> [RuleId] -> Either RuleSetError RuleSet
ruleSet rules off = do
  assertEveryIdIsWellFormed
  assertNoDuplicates
  assertEveryTurnedOffRuleExists
  pure (RuleSet (map tagged rules))
  where
    tagged r =
      RuleEntry
        { ruleEntryRule = r,
          ruleEntryUse = if ruleId r `elem` off then RuleUseTurnedOff else RuleUseRuns
        }

    -- A rule writes its own id as a literal, so this is where one that is not
    -- an id is caught: no suppression could name it, since the parser holds
    -- text to exactly this shape.
    assertEveryIdIsWellFormed =
      case [rid | r <- rules, let rid = ruleId r, not (isValid rid)] of
        [] -> Right ()
        malformed -> Left (RuleSetErrorIdsAreNotIds (NE.fromList malformed))

    assertNoDuplicates =
      case [ids | ids@(_ : _ : _) <- groupSame (sort (map ruleId rules))] of
        [] -> Right ()
        (clashing : _) -> Left (RuleSetErrorTwoRulesByOneId (NE.fromList clashing))

    assertEveryTurnedOffRuleExists =
      case [rid | rid <- off, rid `notElem` map ruleId rules] of
        [] -> Right ()
        missing -> Left (RuleSetErrorTurnedOffRulesDoNotExist (NE.fromList missing))

    groupSame = \case
      [] -> []
      (x : xs) -> let (same, rest) = span (== x) xs in (x : same) : groupSame rest

-- | No rules at all, which is what a caller with nowhere to report a refused set
-- falls back to. Building the shipped set cannot fail, and this is what says so
-- without a partial function.
emptyRuleSet :: RuleSet
emptyRuleSet = RuleSet []

-- | The rules that run, in the order they were registered.
ruleSetRules :: RuleSet -> [Rule]
ruleSetRules rs = [ruleEntryRule e | e <- unRuleSet rs, ruleEntryUse e == RuleUseRuns]

-- | The rules this repository has decided against, which it still knows: a
-- suppression naming one is wrong differently from one naming nothing.
ruleSetTurnedOff :: RuleSet -> [Rule]
ruleSetTurnedOff rs = [ruleEntryRule e | e <- unRuleSet rs, ruleEntryUse e == RuleUseTurnedOff]

-- | Every type of node the rules that run ask to be handed, at every level,
-- which is what the one walk of a module looks for.
ruleSetNodeTypes :: RuleSet -> Set SomeTypeRep
ruleSetNodeTypes rs = S.fromList (concatMap ruleNodeTypes (ruleSetRules rs))

-- | What this run makes of a name somebody wrote down. 'Nothing' is a name
-- nothing here answers to, which is a typo, and means the rule they meant is
-- still running.
useOf :: RuleSet -> RuleId -> Maybe RuleUse
useOf rs rid = ruleEntryUse <$> entryFor rs rid

-- | The rule an id names and whether this run makes it, together, so that a
-- caller asking both cannot get an answer to one and not the other.
ruleAndUse :: RuleSet -> RuleId -> Maybe (Rule, RuleUse)
ruleAndUse rs rid = (\e -> (ruleEntryRule e, ruleEntryUse e)) <$> entryFor rs rid

entryFor :: RuleSet -> RuleId -> Maybe RuleEntry
entryFor rs rid = case [e | e <- unRuleSet rs, ruleId (ruleEntryRule e) == rid] of
  (e : _) -> Just e
  [] -> Nothing

-- | The rule an id names, when this run runs one.
--
-- 'Maybe' buys a repository the ability to add rules at all, and costs this one
-- branch, which is reachable: a report is data on disk, so one produced by
-- another rule set can be handed to this one to render.
--
-- A rule turned off is not one, which keeps its suppressions out of every
-- layer's judging. They are reported instead, by the parser or by the project
-- layer.
ruleFor :: RuleSet -> RuleId -> Maybe Rule
ruleFor rs rid = case entryFor rs rid of
  Just e | ruleEntryUse e == RuleUseRuns -> Just (ruleEntryRule e)
  _ -> Nothing

-- | The rule an id names whether or not this run makes it, which is what a
-- command that talks about a rule rather than running one wants: a rule turned
-- off is still a rule this build can be asked about.
ruleNamed :: RuleSet -> RuleId -> Maybe Rule
ruleNamed rs rid = ruleEntryRule <$> entryFor rs rid

rulesAtLevel :: RuleSet -> Level -> [Rule]
rulesAtLevel rs l = [r | r <- ruleSetRules rs, ruleLevel r == l]

-- | The same set with more ids turned off, which is what a repository's
-- hopinion.yaml does to whatever set the executable was built with.
withoutRules :: [RuleId] -> RuleSet -> Either RuleSetError RuleSet
withoutRules off rs =
  ruleSet
    (map ruleEntryRule (unRuleSet rs))
    (off ++ map ruleId (ruleSetTurnedOff rs))

-- | The scope an annotation about this comment would have to name. A comment
-- inside a declaration is about that declaration as far as the portable scope
-- key is concerned; statement precision is recovered from the span.
scopeOfComment :: ModuleRef -> CommentFact -> ScopeKey
scopeOfComment mk cf =
  case commentFactAttachment cf of
    AttachmentToDecl d -> ScopeKeyOfDecl mk d
    AttachmentToStatement d _ -> ScopeKeyOfDecl mk d
    AttachmentToImport i -> ScopeKeyOfImport mk i
    AttachmentToFile -> ScopeKeyOfFile mk
    AttachmentToExportList -> ScopeKeyOfFile mk
    AttachmentToNothing -> ScopeKeyOfFile mk
