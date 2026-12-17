{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.OrdSpecPerWrittenOutOrd.Rule (rule) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (InstanceAuthor (..), TemplateHaskellUse (..))
import Hopinion.Check.Project.OrdSpecPerWrittenOutOrd.Fact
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
    { ruleId = RuleId "TestOrdSpecPerWrittenOutOrd",
      ruleText =
        "A written-out Ord instance obliges ordSpec @T in the gen package's tests.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = ordSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "Ord" :| []

combinator :: Text
combinator = "ordSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          OrdSpecMade
            { ordSpecMadePackage = pkg,
              ordSpecMadeModuleRef = moduleContextRef ctx,
              ordSpecMadeKind = moduleContextComponent ctx,
              ordSpecMadeSpan = instanceFactSpan inst,
              ordSpecMadeDecl = instanceDecl inst,
              ordSpecMadeClassName = instanceFactClass inst,
              ordSpecMadeTypeHead = instanceFactType inst,
              ordSpecMadeAuthor = instanceAuthorOf inst
            }
    )
    (obligatingInstances classes ctx)
  mapM_
    ( \th ->
        insert_
          OrdSpecMet
            { ordSpecMetPackage = pkg,
              ordSpecMetKind = moduleContextComponent ctx,
              ordSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          OrdSpecTemplateHaskell
            { ordSpecTemplateHaskellPackage = pkg,
              ordSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              ordSpecTemplateHaskellKind = moduleContextComponent ctx,
              ordSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              ordSpecTemplateHaskellUse = use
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
      [ OrdSpecTemplateHaskellPackage ==. pkg,
        OrdSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc OrdSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  made <-
    map entityVal
      <$> selectList
        [ OrdSpecMadePackage ==. pkg,
          OrdSpecMadeKind ==. ComponentKindLib,
          OrdSpecMadeAuthor ==. InstanceAuthorPerson
        ]
        [Asc OrdSpecMadeModuleRef, Asc OrdSpecMadeId]
  met <-
    map (ordSpecMetTypeHead . entityVal)
      <$> selectList
        [ OrdSpecMetPackage ==. tests,
          OrdSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . ordSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ OrdSpecTemplateHaskellPackage ==. tests,
          OrdSpecTemplateHaskellKind ==. ComponentKindTest,
          OrdSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc OrdSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(ordSpecMadeClassName m, ordSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> ordSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (ordSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (ordSpecMadeTypeHead m) [] "`Test.Syd.Validity`" (moduleRefModule (ordSpecMadeModuleRef m)) pkg home, genValidInstanceFix (ordSpecMadeTypeHead m) (moduleRefModule (ordSpecMadeModuleRef m)) pkg home],
              findingScope = ScopeKeyOfDecl (ordSpecMadeModuleRef m) (ordSpecMadeDecl m),
              findingSpan = ordSpecMadeSpan m,
              findingMessage = obligationMessage combinator (ordSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

recordGenerated :: CompiledModules -> PackageName -> OrdSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (ordSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (ordSpecMadeClassName m, ordSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ OrdSpecMadePackage ==. pkg,
          OrdSpecMadeModuleRef ==. ordSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          OrdSpecMade
            { ordSpecMadePackage = pkg,
              ordSpecMadeModuleRef = ordSpecTemplateHaskellModuleRef s,
              ordSpecMadeKind = ordSpecTemplateHaskellKind s,
              ordSpecMadeSpan = wholeFileSpan file,
              ordSpecMadeDecl = generatedInstanceDecl cls th,
              ordSpecMadeClassName = cls,
              ordSpecMadeTypeHead = th,
              ordSpecMadeAuthor = InstanceAuthorTemplateHaskell
            }
    )
    (generatedInstances classes declared recorded)
