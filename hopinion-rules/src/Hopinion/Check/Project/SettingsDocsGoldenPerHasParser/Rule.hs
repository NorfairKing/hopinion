{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.SettingsDocsGoldenPerHasParser.Rule (rule) where

import Control.Monad (filterM, unless)
import Control.Monad.IO.Class (liftIO)
import Data.List (find, nub)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (TemplateHaskellUse (..))
import Hopinion.Check.Project.SettingsDocsGoldenPerHasParser.Fact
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
    { ruleId = RuleId "TestSettingsDocsGoldenPerHasParser",
      ruleText =
        "A type run with runSettingsParser obliges a golden of its documentation.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = settingsDocsGoldenMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "HasParser" :| []

combinator :: Text
combinator = "goldenSettingsReferenceDocumentationSpec"

-- | What makes a type one a program runs, and so the only types this rule asks
-- about: documenting the parser a program runs documents every parser it is
-- built from.
runner :: Text
runner = "runSettingsParser"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          SettingsDocsGoldenMade
            { settingsDocsGoldenMadePackage = pkg,
              settingsDocsGoldenMadeModuleRef = moduleContextRef ctx,
              settingsDocsGoldenMadeKind = moduleContextComponent ctx,
              settingsDocsGoldenMadeSpan = instanceFactSpan inst,
              settingsDocsGoldenMadeDecl = instanceDecl inst,
              settingsDocsGoldenMadeClassName = instanceFactClass inst,
              settingsDocsGoldenMadeTypeHead = instanceFactType inst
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
            SettingsDocsGoldenCaller
              { settingsDocsGoldenCallerPackage = pkg,
                settingsDocsGoldenCallerFile = StoredPath (moduleContextPath ctx)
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
          SettingsDocsGoldenMet
            { settingsDocsGoldenMetPackage = pkg,
              settingsDocsGoldenMetKind = moduleContextComponent ctx,
              settingsDocsGoldenMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          SettingsDocsGoldenTemplateHaskell
            { settingsDocsGoldenTemplateHaskellPackage = pkg,
              settingsDocsGoldenTemplateHaskellModuleRef = moduleContextRef ctx,
              settingsDocsGoldenTemplateHaskellKind = moduleContextComponent ctx,
              settingsDocsGoldenTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              settingsDocsGoldenTemplateHaskellUse = use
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
      [ SettingsDocsGoldenTemplateHaskellPackage ==. pkg,
        SettingsDocsGoldenTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc SettingsDocsGoldenTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  recordCalledAt compiled pkg
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  calledAt <-
    map (settingsDocsGoldenCalledAtTypeHead . entityVal)
      <$> selectList [SettingsDocsGoldenCalledAtPackage ==. pkg] []
  made <-
    filter (\m -> settingsDocsGoldenMadeTypeHead m `elem` calledAt) . map entityVal
      <$> selectList
        [ SettingsDocsGoldenMadePackage ==. pkg,
          SettingsDocsGoldenMadeKind ==. ComponentKindLib
        ]
        [Asc SettingsDocsGoldenMadeModuleRef, Asc SettingsDocsGoldenMadeId]
  met <-
    map (settingsDocsGoldenMetTypeHead . entityVal)
      <$> selectList
        [ SettingsDocsGoldenMetPackage ==. tests,
          SettingsDocsGoldenMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . settingsDocsGoldenTemplateHaskellFile . entityVal)
      <$> selectList
        [ SettingsDocsGoldenTemplateHaskellPackage ==. tests,
          SettingsDocsGoldenTemplateHaskellKind ==. ComponentKindTest,
          SettingsDocsGoldenTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc SettingsDocsGoldenTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(settingsDocsGoldenMadeClassName m, settingsDocsGoldenMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> settingsDocsGoldenMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (settingsDocsGoldenMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (settingsDocsGoldenMadeTypeHead m) ["\"test_resources/<name>.txt\"", "\"<program name>\""] "`OptEnvConf.Test`" (moduleRefModule (settingsDocsGoldenMadeModuleRef m)) pkg home, "Add `opt-env-conf-test` to the dependencies of that test suite if it is not there yet.", "Run the test suite with `--golden-start` to write the golden file, and commit it."],
              findingScope = ScopeKeyOfDecl (settingsDocsGoldenMadeModuleRef m) (settingsDocsGoldenMadeDecl m),
              findingSpan = settingsDocsGoldenMadeSpan m,
              findingMessage = obligationMessage combinator (settingsDocsGoldenMadeTypeHead m) pkg home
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
      [ SettingsDocsGoldenMadePackage ==. pkg,
        SettingsDocsGoldenMadeKind ==. ComponentKindLib
      ]
      []
  unless (null obliging) $ do
    callers <-
      map (unStoredPath . settingsDocsGoldenCallerFile . entityVal)
        <$> selectList [SettingsDocsGoldenCallerPackage ==. pkg] [Asc SettingsDocsGoldenCallerId]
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
            SettingsDocsGoldenCalledAt
              { settingsDocsGoldenCalledAtPackage = pkg,
                settingsDocsGoldenCalledAtTypeHead = TypeHead (typeConstructorName tc)
              }
      )
      (nub called)

recordGenerated :: CompiledModules -> PackageName -> SettingsDocsGoldenTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (settingsDocsGoldenTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (settingsDocsGoldenMadeClassName m, settingsDocsGoldenMadeTypeHead m)) . entityVal)
      <$> selectList
        [ SettingsDocsGoldenMadePackage ==. pkg,
          SettingsDocsGoldenMadeModuleRef ==. settingsDocsGoldenTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          SettingsDocsGoldenMade
            { settingsDocsGoldenMadePackage = pkg,
              settingsDocsGoldenMadeModuleRef = settingsDocsGoldenTemplateHaskellModuleRef s,
              settingsDocsGoldenMadeKind = settingsDocsGoldenTemplateHaskellKind s,
              settingsDocsGoldenMadeSpan = wholeFileSpan file,
              settingsDocsGoldenMadeDecl = generatedInstanceDecl cls th,
              settingsDocsGoldenMadeClassName = cls,
              settingsDocsGoldenMadeTypeHead = th
            }
    )
    (generatedInstances classes declared recorded)
