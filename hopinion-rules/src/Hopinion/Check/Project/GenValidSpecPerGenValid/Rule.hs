{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref GenValidSpecPerGenValid]
-- [check:ref ObligationPipeline]
module Hopinion.Check.Project.GenValidSpecPerGenValid.Rule (rule) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (TemplateHaskellUse (..))
import Hopinion.Check.Project.GenValidSpecPerGenValid.Fact
import Hopinion.Compiled (CompiledModules, declaredInstancesOf)
import Hopinion.Facts.Component (ComponentKind (..))
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "TestGenValidSpecPerGenValid",
      ruleText =
        "A GenValid instance obliges genValidSpec @T in the gen package's test\
        \ suite.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = genValidSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "GenValid" :| []

combinator :: Text
combinator = "genValidSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          GenValidSpecMade
            { genValidSpecMadePackage = pkg,
              genValidSpecMadeModuleRef = moduleContextRef ctx,
              genValidSpecMadeKind = moduleContextComponent ctx,
              genValidSpecMadeSpan = instanceFactSpan inst,
              genValidSpecMadeDecl = instanceDecl inst,
              genValidSpecMadeClassName = instanceFactClass inst,
              genValidSpecMadeTypeHead = instanceFactType inst
            }
    )
    (obligatingInstances classes ctx)
  mapM_
    ( \th ->
        insert_
          GenValidSpecMet
            { genValidSpecMetPackage = pkg,
              genValidSpecMetKind = moduleContextComponent ctx,
              genValidSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          GenValidSpecTemplateHaskell
            { genValidSpecTemplateHaskellPackage = pkg,
              genValidSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              genValidSpecTemplateHaskellKind = moduleContextComponent ctx,
              genValidSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              genValidSpecTemplateHaskellUse = use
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
      [ GenValidSpecTemplateHaskellPackage ==. pkg,
        GenValidSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc GenValidSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  made <-
    map entityVal
      <$> selectList
        [ GenValidSpecMadePackage ==. pkg,
          GenValidSpecMadeKind ==. ComponentKindLib
        ]
        [Asc GenValidSpecMadeModuleRef, Asc GenValidSpecMadeId]
  met <-
    map (genValidSpecMetTypeHead . entityVal)
      <$> selectList
        [ GenValidSpecMetPackage ==. tests,
          GenValidSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . genValidSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ GenValidSpecTemplateHaskellPackage ==. tests,
          GenValidSpecTemplateHaskellKind ==. ComponentKindTest,
          GenValidSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc GenValidSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(genValidSpecMadeClassName m, genValidSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> genValidSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (genValidSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (genValidSpecMadeTypeHead m) [] "`Test.Syd.Validity`" (moduleRefModule (genValidSpecMadeModuleRef m)) pkg home],
              findingScope = ScopeKeyOfDecl (genValidSpecMadeModuleRef m) (genValidSpecMadeDecl m),
              findingSpan = genValidSpecMadeSpan m,
              findingMessage = obligationMessage combinator (genValidSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

recordGenerated :: CompiledModules -> PackageName -> GenValidSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (genValidSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (genValidSpecMadeClassName m, genValidSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ GenValidSpecMadePackage ==. pkg,
          GenValidSpecMadeModuleRef ==. genValidSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          GenValidSpecMade
            { genValidSpecMadePackage = pkg,
              genValidSpecMadeModuleRef = genValidSpecTemplateHaskellModuleRef s,
              genValidSpecMadeKind = genValidSpecTemplateHaskellKind s,
              genValidSpecMadeSpan = wholeFileSpan file,
              genValidSpecMadeDecl = generatedInstanceDecl cls th,
              genValidSpecMadeClassName = cls,
              genValidSpecMadeTypeHead = th
            }
    )
    (generatedInstances classes declared recorded)
