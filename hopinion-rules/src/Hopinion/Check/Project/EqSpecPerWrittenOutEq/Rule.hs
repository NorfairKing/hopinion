{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.EqSpecPerWrittenOutEq.Rule (rule) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (InstanceAuthor (..), TemplateHaskellUse (..))
import Hopinion.Check.Project.EqSpecPerWrittenOutEq.Fact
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
    { ruleId = RuleId "TestEqSpecPerWrittenOutEq",
      ruleText =
        "A written-out Eq instance obliges eqSpec @T in the gen package's tests.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = eqSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "Eq" :| []

combinator :: Text
combinator = "eqSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          EqSpecMade
            { eqSpecMadePackage = pkg,
              eqSpecMadeModuleRef = moduleContextRef ctx,
              eqSpecMadeKind = moduleContextComponent ctx,
              eqSpecMadeSpan = instanceFactSpan inst,
              eqSpecMadeDecl = instanceDecl inst,
              eqSpecMadeClassName = instanceFactClass inst,
              eqSpecMadeTypeHead = instanceFactType inst,
              eqSpecMadeAuthor = instanceAuthorOf inst
            }
    )
    (obligatingInstances classes ctx)
  mapM_
    ( \th ->
        insert_
          EqSpecMet
            { eqSpecMetPackage = pkg,
              eqSpecMetKind = moduleContextComponent ctx,
              eqSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          EqSpecTemplateHaskell
            { eqSpecTemplateHaskellPackage = pkg,
              eqSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              eqSpecTemplateHaskellKind = moduleContextComponent ctx,
              eqSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              eqSpecTemplateHaskellUse = use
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
      [ EqSpecTemplateHaskellPackage ==. pkg,
        EqSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc EqSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  made <-
    map entityVal
      <$> selectList
        [ EqSpecMadePackage ==. pkg,
          EqSpecMadeKind ==. ComponentKindLib,
          EqSpecMadeAuthor ==. InstanceAuthorPerson
        ]
        [Asc EqSpecMadeModuleRef, Asc EqSpecMadeId]
  met <-
    map (eqSpecMetTypeHead . entityVal)
      <$> selectList
        [ EqSpecMetPackage ==. tests,
          EqSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . eqSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ EqSpecTemplateHaskellPackage ==. tests,
          EqSpecTemplateHaskellKind ==. ComponentKindTest,
          EqSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc EqSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(eqSpecMadeClassName m, eqSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> eqSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (eqSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (eqSpecMadeTypeHead m) [] "`Test.Syd.Validity`" (moduleRefModule (eqSpecMadeModuleRef m)) pkg home, genValidInstanceFix (eqSpecMadeTypeHead m) (moduleRefModule (eqSpecMadeModuleRef m)) pkg home],
              findingScope = ScopeKeyOfDecl (eqSpecMadeModuleRef m) (eqSpecMadeDecl m),
              findingSpan = eqSpecMadeSpan m,
              findingMessage = obligationMessage combinator (eqSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

recordGenerated :: CompiledModules -> PackageName -> EqSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (eqSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (eqSpecMadeClassName m, eqSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ EqSpecMadePackage ==. pkg,
          EqSpecMadeModuleRef ==. eqSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          EqSpecMade
            { eqSpecMadePackage = pkg,
              eqSpecMadeModuleRef = eqSpecTemplateHaskellModuleRef s,
              eqSpecMadeKind = eqSpecTemplateHaskellKind s,
              eqSpecMadeSpan = wholeFileSpan file,
              eqSpecMadeDecl = generatedInstanceDecl cls th,
              eqSpecMadeClassName = cls,
              eqSpecMadeTypeHead = th,
              eqSpecMadeAuthor = InstanceAuthorTemplateHaskell
            }
    )
    (generatedInstances classes declared recorded)
