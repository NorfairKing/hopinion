{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a rule is, and what running one produces.
--
-- Checks are values in a registry rather than instances of a class: no generic
-- code is polymorphic in a check type, so a record of functions is the right
-- encoding.
module Hopinion.Rule
  ( Finding (..),
    CheckResult (..),
    ModuleCheck (..),
    moduleCheckFindings,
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
    RuleSet,
    RuleUse (..),
    ruleSet,
    emptyRuleSet,
    ruleSetRules,
    ruleSetTurnedOff,
    useOf,
    ruleFor,
    rulesAtLevel,
    withoutRules,
    scopeOfComment,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Database.Persist.Sql (Migration)
import GHC.Generics (Generic)
import Hopinion.Comment
import Hopinion.Compiled (CompiledModules)
import Hopinion.Facts
import Hopinion.Rule.Id
import Hopinion.Store (Carry, Query)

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

-- | What a rule has to say, which is what it found and nothing else.
--
-- There is no third answer. A rule that cannot tell would have to be told
-- something it does not have, and every way that happens is either a demand on
-- the build, which fails the run, or a question narrowed until it is answerable.
-- See generated-code.md.
newtype CheckResult = CheckResult
  { checkResultFindings :: [Finding]
  }
  deriving stock (Show, Eq, Generic)

instance Validity CheckResult

instance Semigroup CheckResult where
  a <> b =
    CheckResult
      { checkResultFindings = checkResultFindings a ++ checkResultFindings b
      }

instance Monoid CheckResult where
  mempty = noResult

noResult :: CheckResult
noResult = CheckResult {checkResultFindings = []}

findingsResult :: [Finding] -> CheckResult
findingsResult fs = CheckResult {checkResultFindings = fs}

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
-- Pure, and over the source alone. A module rule that wants what the compiler
-- wrote down would take it as a second argument, and the module phase would
-- read a file for it; that existed before any rule needed it, so it went, and
-- it comes back with the first rule that does. What a package or project rule
-- asks the compiler is unaffected, since those already run in IO.
newtype ModuleCheck = FromSource (ModuleContext -> CheckResult)

moduleCheckFindings :: ModuleCheck -> ModuleContext -> CheckResult
moduleCheckFindings (FromSource f) = f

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
    -- | What the rule asks for, in one sentence.
    ruleText :: !Text,
    -- | Why it asks for it: what goes wrong in code that does not, said well
    -- enough that a reader who has just been stopped by it can decide whether
    -- to fix the code or to write the suppression.
    --
    -- A rule that cannot answer this is a rule nobody will believe, and a
    -- suppression written by someone who was never told why is a suppression
    -- written to make a check shut up.
    ruleWhy :: !Text,
    ruleImpl :: !RuleImpl
  }

-- | Whether a rule in a set is one this run makes.
--
-- Two constructors rather than a 'Bool', and carried beside the rule rather
-- than kept as a second list, because a rule that has been turned off is still
-- a rule this run knows about: a suppression naming it is a suppression to
-- remove, and a suppression naming a rule nobody has heard of is a typo.
data RuleUse
  = RuleRuns
  | RuleTurnedOff
  deriving stock (Show, Eq, Generic)

instance Validity RuleUse

-- | One rule, and whether this run makes it.
data RuleEntry = RuleEntry
  { entryRule :: !Rule,
    entryUse :: !RuleUse
  }

-- | The rules a run is made of.
--
-- A value rather than a constant, because that is what "a repository adds rules
-- of its own and turns some of these off" means. Everything that used to read a
-- module-level list now takes one of these, which is also what makes the two
-- halves of a run agree: the set that produced a report is the set that renders
-- it and the set a suppression is judged against.
--
-- One list, in the order the rules were registered. It was two lists and a
-- @Map RuleId Rule@ built from them, which is an index stored beside its own
-- source: a state where the index disagrees with the lists was representable
-- and meant nothing. What the index bought was a lookup per finding rather than
-- a scan, over a list that is a hundred rules long at its largest, which is not
-- worth a second copy of the data and an invariant to keep.
--
-- A @Map RuleId Rule@ on its own is the shape this looks like it wants and is
-- not. A rule carries its own id, so a map keyed on one has a state where the
-- key and the rule disagree; and building that map from a list is where a
-- duplicate id would be silently resolved rather than loudly refused, which is
-- the one thing 'ruleSet' exists to do.
newtype RuleSet = RuleSet {ruleSetEntries :: [RuleEntry]}

-- | A set from the rules that are to run and the ids that are not.
--
-- Two ids the same is refused rather than resolved. An id is what a suppression
-- names and what a report prints, so a set holding two rules by one name has
-- two answers to what that name means, and whichever it picked would be
-- arbitrary. This is the whole of what "ids must be unique" is enforced by, now
-- that they are not a closed enum the compiler can check.
--
-- Turning off an id nothing answers to is refused too, because it is a typo in
-- the one place a typo means "and the rule you meant is still running".
ruleSet :: [Rule] -> [RuleId] -> Either Text RuleSet
ruleSet rules off = do
  assertEveryIdIsWellFormed
  assertNoDuplicates
  assertEveryTurnedOffRuleExists
  pure (RuleSet (map tagged rules))
  where
    tagged r =
      RuleEntry
        { entryRule = r,
          entryUse = if ruleId r `elem` off then RuleTurnedOff else RuleRuns
        }

    -- A rule writes its own id as a literal, so this is where a literal that is
    -- not an id is caught. It has to be caught somewhere: a suppression naming
    -- it could not be written, since the parser that reads one holds text to
    -- exactly this shape.
    assertEveryIdIsWellFormed =
      case [rid | r <- rules, let rid = ruleId r, not (isValid rid)] of
        [] -> Right ()
        malformed ->
          Left
            ( T.concat
                [ "These rule ids are not ids: ",
                  T.intercalate ", " (map ruleIdText malformed),
                  ". An id is PascalCase, alphanumeric, and holds no colon."
                ]
            )

    assertNoDuplicates =
      case [ids | ids@(_ : _ : _) <- groupSame (sort (map ruleId rules))] of
        [] -> Right ()
        (clashing : _) ->
          Left
            ( T.concat
                [ "Two rules are called ",
                  T.intercalate ", " (map ruleIdText clashing),
                  ". An id is what a suppression names, so it has to mean one rule."
                ]
            )

    assertEveryTurnedOffRuleExists =
      case [rid | rid <- off, rid `notElem` map ruleId rules] of
        [] -> Right ()
        missing ->
          Left
            ( T.concat
                [ "There is no rule called ",
                  T.intercalate ", " (map ruleIdText missing),
                  ". Turning off a name nothing answers to leaves the rule you meant running."
                ]
            )

    groupSame [] = []
    groupSame (x : xs) = let (same, rest) = span (== x) xs in (x : same) : groupSame rest

-- | No rules at all, which is a run that reports nothing and says so.
--
-- A real answer rather than a hole: a run with no rules finds nothing because
-- nothing was asked, and @--stats@ says which of the two a quiet report is.
emptyRuleSet :: RuleSet
emptyRuleSet = RuleSet []

-- | The rules that run, in the order they were registered.
ruleSetRules :: RuleSet -> [Rule]
ruleSetRules rs = [entryRule e | e <- ruleSetEntries rs, entryUse e == RuleRuns]

-- | The rules this repository has decided against, which are still rules it
-- knows: a suppression naming one has a different thing wrong with it from a
-- suppression naming nothing at all.
ruleSetTurnedOff :: RuleSet -> [Rule]
ruleSetTurnedOff rs = [entryRule e | e <- ruleSetEntries rs, entryUse e == RuleTurnedOff]

-- | What this run makes of a name somebody wrote down.
--
-- Three answers in two types rather than a third type of its own: 'Nothing' is
-- a name nothing here has ever answered to, which is a typo and means the rule
-- whoever wrote it meant is still running.
useOf :: RuleSet -> RuleId -> Maybe RuleUse
useOf rs rid = entryUse <$> entryFor rs rid

entryFor :: RuleSet -> RuleId -> Maybe RuleEntry
entryFor rs rid = case [e | e <- ruleSetEntries rs, ruleId (entryRule e) == rid] of
  (e : _) -> Just e
  [] -> Nothing

-- | The rule an id names, when this run runs one.
--
-- 'Maybe', where a closed enum made this total. What is bought by that is a
-- repository being able to add a rule at all; what it costs is this one branch,
-- and the branch is reachable rather than dead: a report is data on disk, so
-- one produced by another rule set can be handed to this one to render.
--
-- A rule that has been turned off is not one, which is what keeps its
-- suppressions out of every layer's judging. They are reported instead, by the
-- parser when they are read from source and by the project layer when they
-- arrive in facts some other run wrote.
ruleFor :: RuleSet -> RuleId -> Maybe Rule
ruleFor rs rid = case entryFor rs rid of
  Just e | entryUse e == RuleRuns -> Just (entryRule e)
  _ -> Nothing

rulesAtLevel :: RuleSet -> Level -> [Rule]
rulesAtLevel rs l = [r | r <- ruleSetRules rs, ruleLevel r == l]

-- | The same set with more ids turned off, which is what a repository's
-- hopinion.yaml does to whatever set the executable was built with.
withoutRules :: [RuleId] -> RuleSet -> Either Text RuleSet
withoutRules off rs =
  ruleSet
    (map entryRule (ruleSetEntries rs))
    (off ++ map ruleId (ruleSetTurnedOff rs))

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
