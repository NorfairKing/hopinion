{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.HashableSpecPerWrittenOutHashable.Rule (rule) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (InstanceAuthor (..), TemplateHaskellUse (..))
import Hopinion.Check.Project.HashableSpecPerWrittenOutHashable.Fact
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
    { ruleId = RuleId "TestHashableSpecPerWrittenOutHashable",
      ruleText =
        "A written-out Hashable instance obliges hashableSpec @T in the gen tests.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = hashableSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "Hashable" :| []

combinator :: Text
combinator = "hashableSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          HashableSpecMade
            { hashableSpecMadePackage = pkg,
              hashableSpecMadeModuleRef = moduleContextRef ctx,
              hashableSpecMadeKind = moduleContextComponent ctx,
              hashableSpecMadeSpan = instanceFactSpan inst,
              hashableSpecMadeDecl = instanceDecl inst,
              hashableSpecMadeClassName = instanceFactClass inst,
              hashableSpecMadeTypeHead = instanceFactType inst,
              hashableSpecMadeAuthor = instanceAuthorOf inst
            }
    )
    (obligatingInstances classes ctx)
  mapM_
    ( \th ->
        insert_
          HashableSpecMet
            { hashableSpecMetPackage = pkg,
              hashableSpecMetKind = moduleContextComponent ctx,
              hashableSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          HashableSpecTemplateHaskell
            { hashableSpecTemplateHaskellPackage = pkg,
              hashableSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              hashableSpecTemplateHaskellKind = moduleContextComponent ctx,
              hashableSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              hashableSpecTemplateHaskellUse = use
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
      [ HashableSpecTemplateHaskellPackage ==. pkg,
        HashableSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc HashableSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  made <-
    map entityVal
      <$> selectList
        [ HashableSpecMadePackage ==. pkg,
          HashableSpecMadeKind ==. ComponentKindLib,
          HashableSpecMadeAuthor ==. InstanceAuthorPerson
        ]
        [Asc HashableSpecMadeModuleRef, Asc HashableSpecMadeId]
  met <-
    map (hashableSpecMetTypeHead . entityVal)
      <$> selectList
        [ HashableSpecMetPackage ==. tests,
          HashableSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . hashableSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ HashableSpecTemplateHaskellPackage ==. tests,
          HashableSpecTemplateHaskellKind ==. ComponentKindTest,
          HashableSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc HashableSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(hashableSpecMadeClassName m, hashableSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> hashableSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (hashableSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (hashableSpecMadeTypeHead m) [] "`Test.Syd.Validity.Hashable` in genvalidity-sydtest-hashable" (moduleRefModule (hashableSpecMadeModuleRef m)) pkg home, genValidInstanceFix (hashableSpecMadeTypeHead m) (moduleRefModule (hashableSpecMadeModuleRef m)) pkg home],
              findingScope = ScopeKeyOfDecl (hashableSpecMadeModuleRef m) (hashableSpecMadeDecl m),
              findingSpan = hashableSpecMadeSpan m,
              findingMessage = obligationMessage combinator (hashableSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

recordGenerated :: CompiledModules -> PackageName -> HashableSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (hashableSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (hashableSpecMadeClassName m, hashableSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ HashableSpecMadePackage ==. pkg,
          HashableSpecMadeModuleRef ==. hashableSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          HashableSpecMade
            { hashableSpecMadePackage = pkg,
              hashableSpecMadeModuleRef = hashableSpecTemplateHaskellModuleRef s,
              hashableSpecMadeKind = hashableSpecTemplateHaskellKind s,
              hashableSpecMadeSpan = wholeFileSpan file,
              hashableSpecMadeDecl = generatedInstanceDecl cls th,
              hashableSpecMadeClassName = cls,
              hashableSpecMadeTypeHead = th,
              hashableSpecMadeAuthor = InstanceAuthorTemplateHaskell
            }
    )
    (generatedInstances classes declared recorded)
