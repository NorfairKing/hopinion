{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.SettingsLintSpecPerHasParser.Rule (rule) where

import Control.Monad (filterM, unless)
import Control.Monad.IO.Class (liftIO)
import Data.List (find, nub)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (TemplateHaskellUse (..))
import Hopinion.Check.Project.SettingsLintSpecPerHasParser.Fact
import Hopinion.Compiled (CompiledModules, compiledModuleOf, declaredInstancesOf)
import Hopinion.Facts.Component (ComponentKind (..))
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Hie (TypeConstructor (..), compiledModuleCallTypes)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "TestSettingsLintSpecPerHasParser",
      ruleText =
        "A type run with runSettingsParser obliges settingsLintSpec @T in its tests.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = settingsLintSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "HasParser" :| []

combinator :: Text
combinator = "settingsLintSpec"

-- | What makes a type one a program runs, and so the only types this rule asks
-- about: linting the parser a program runs lints every parser it is built
-- from.
runner :: Text
runner = "runSettingsParser"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          SettingsLintSpecMade
            { settingsLintSpecMadePackage = pkg,
              settingsLintSpecMadeModuleRef = moduleContextRef ctx,
              settingsLintSpecMadeKind = moduleContextComponent ctx,
              settingsLintSpecMadeSpan = instanceFactSpan inst,
              settingsLintSpecMadeDecl = instanceDecl inst,
              settingsLintSpecMadeClassName = instanceFactClass inst,
              settingsLintSpecMadeTypeHead = instanceFactType inst
            }
    )
    (obligatingInstances classes ctx)
  -- Every module of the library and the executables that parsed, because the
  -- type a call is at is the compiler's answer, read when the findings are
  -- drawn, and only a module that parsed is one a build is held to having
  -- compiled.
  let caller :: Carry
      caller = case moduleContextSyntax ctx of
        ModuleSyntaxParsed _ _ ->
          insert_
            SettingsLintSpecCaller
              { settingsLintSpecCallerPackage = pkg,
                settingsLintSpecCallerFile = StoredPath (moduleContextPath ctx)
              }
        ModuleSyntaxFailed _ _ -> pure ()
        ModuleSyntaxNotHaskellSource -> pure ()
  case moduleContextComponent ctx of
    ComponentKindLib -> caller
    ComponentKindApp -> caller
    ComponentKindTest -> pure ()
    ComponentKindBench -> pure ()
  mapM_
    ( \th ->
        insert_
          SettingsLintSpecMet
            { settingsLintSpecMetPackage = pkg,
              settingsLintSpecMetKind = moduleContextComponent ctx,
              settingsLintSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          SettingsLintSpecTemplateHaskell
            { settingsLintSpecTemplateHaskellPackage = pkg,
              settingsLintSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              settingsLintSpecTemplateHaskellKind = moduleContextComponent ctx,
              settingsLintSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              settingsLintSpecTemplateHaskellUse = use
            }
  case moduleTemplateHaskell ctx of
    TemplateHaskellUseNone -> pure ()
    TemplateHaskellUseQuasiQuotes -> generates TemplateHaskellUseQuasiQuotes
    TemplateHaskellUseSplices -> generates TemplateHaskellUseSplices

findings :: CompiledModules -> Query CheckResult
findings compiled = do
  names <- packageNames
  mconcat <$> traverse (findingsIn compiled) names

findingsIn :: CompiledModules -> PackageName -> Query CheckResult
findingsIn compiled pkg = do
  generating <-
    selectList
      [ SettingsLintSpecTemplateHaskellPackage ==. pkg,
        SettingsLintSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc SettingsLintSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  recordCalledAt compiled pkg
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  calledAt <-
    map (settingsLintSpecCalledAtTypeHead . entityVal)
      <$> selectList [SettingsLintSpecCalledAtPackage ==. pkg] []
  made <-
    filter (\m -> settingsLintSpecMadeTypeHead m `elem` calledAt) . map entityVal
      <$> selectList
        [ SettingsLintSpecMadePackage ==. pkg,
          SettingsLintSpecMadeKind ==. ComponentKindLib
        ]
        [Asc SettingsLintSpecMadeModuleRef, Asc SettingsLintSpecMadeId]
  met <-
    map (settingsLintSpecMetTypeHead . entityVal)
      <$> selectList
        [ SettingsLintSpecMetPackage ==. tests,
          SettingsLintSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . settingsLintSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ SettingsLintSpecTemplateHaskellPackage ==. tests,
          SettingsLintSpecTemplateHaskellKind ==. ComponentKindTest,
          SettingsLintSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc SettingsLintSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(settingsLintSpecMadeClassName m, settingsLintSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> settingsLintSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (settingsLintSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (settingsLintSpecMadeTypeHead m) [] "`OptEnvConf.Test`" (moduleRefModule (settingsLintSpecMadeModuleRef m)) pkg home, "Add `opt-env-conf-test` to the dependencies of that test suite if it is not there yet."],
              findingScope = ScopeKeyOfDecl (settingsLintSpecMadeModuleRef m) (settingsLintSpecMadeDecl m),
              findingSpan = settingsLintSpecMadeSpan m,
              findingMessage = obligationMessage combinator (settingsLintSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

-- | The types this package's library and executables call 'runner' at, as the
-- compiler says.
--
-- Only for a package whose library makes an obligation of this rule at all,
-- because every module that may call is read, and reading a compiled module
-- costs more than parsing it did.
recordCalledAt :: CompiledModules -> PackageName -> Query ()
recordCalledAt compiled pkg = do
  obliging <-
    selectList
      [ SettingsLintSpecMadePackage ==. pkg,
        SettingsLintSpecMadeKind ==. ComponentKindLib
      ]
      []
  unless (null obliging) $ do
    callers <-
      map (unStoredPath . settingsLintSpecCallerFile . entityVal)
        <$> selectList [SettingsLintSpecCallerPackage ==. pkg] [Asc SettingsLintSpecCallerId]
    called <-
      liftIO
        ( concat
            <$> traverse
              ( \file -> do
                  c <- compiledModuleOf file compiled
                  pure (compiledModuleCallTypes c runner (NE.toList classes))
              )
              callers
        )
    mapM_
      ( \tc ->
          insert_
            SettingsLintSpecCalledAt
              { settingsLintSpecCalledAtPackage = pkg,
                settingsLintSpecCalledAtTypeHead = TypeHead (typeConstructorName tc)
              }
      )
      (nub called)

recordGenerated :: CompiledModules -> PackageName -> SettingsLintSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (settingsLintSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (settingsLintSpecMadeClassName m, settingsLintSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ SettingsLintSpecMadePackage ==. pkg,
          SettingsLintSpecMadeModuleRef ==. settingsLintSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          SettingsLintSpecMade
            { settingsLintSpecMadePackage = pkg,
              settingsLintSpecMadeModuleRef = settingsLintSpecTemplateHaskellModuleRef s,
              settingsLintSpecMadeKind = settingsLintSpecTemplateHaskellKind s,
              settingsLintSpecMadeSpan = wholeFileSpan file,
              settingsLintSpecMadeDecl = generatedInstanceDecl cls th,
              settingsLintSpecMadeClassName = cls,
              settingsLintSpecMadeTypeHead = th
            }
    )
    (generatedInstances classes declared recorded)
