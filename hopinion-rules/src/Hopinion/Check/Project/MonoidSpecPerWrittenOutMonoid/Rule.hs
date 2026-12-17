{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.MonoidSpecPerWrittenOutMonoid.Rule (rule) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (InstanceAuthor (..), TemplateHaskellUse (..))
import Hopinion.Check.Project.MonoidSpecPerWrittenOutMonoid.Fact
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
    { ruleId = RuleId "TestMonoidSpecPerWrittenOutMonoid",
      ruleText =
        "A written-out Monoid instance obliges monoidSpec @T in the gen package's\
        \ tests.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = monoidSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "Monoid" :| []

combinator :: Text
combinator = "monoidSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          MonoidSpecMade
            { monoidSpecMadePackage = pkg,
              monoidSpecMadeModuleRef = moduleContextRef ctx,
              monoidSpecMadeKind = moduleContextComponent ctx,
              monoidSpecMadeSpan = instanceFactSpan inst,
              monoidSpecMadeDecl = instanceDecl inst,
              monoidSpecMadeClassName = instanceFactClass inst,
              monoidSpecMadeTypeHead = instanceFactType inst,
              monoidSpecMadeAuthor = instanceAuthorOf inst
            }
    )
    (obligatingInstances classes ctx)
  mapM_
    ( \th ->
        insert_
          MonoidSpecMet
            { monoidSpecMetPackage = pkg,
              monoidSpecMetKind = moduleContextComponent ctx,
              monoidSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          MonoidSpecTemplateHaskell
            { monoidSpecTemplateHaskellPackage = pkg,
              monoidSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              monoidSpecTemplateHaskellKind = moduleContextComponent ctx,
              monoidSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              monoidSpecTemplateHaskellUse = use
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
      [ MonoidSpecTemplateHaskellPackage ==. pkg,
        MonoidSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc MonoidSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  made <-
    map entityVal
      <$> selectList
        [ MonoidSpecMadePackage ==. pkg,
          MonoidSpecMadeKind ==. ComponentKindLib,
          MonoidSpecMadeAuthor ==. InstanceAuthorPerson
        ]
        [Asc MonoidSpecMadeModuleRef, Asc MonoidSpecMadeId]
  met <-
    map (monoidSpecMetTypeHead . entityVal)
      <$> selectList
        [ MonoidSpecMetPackage ==. tests,
          MonoidSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . monoidSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ MonoidSpecTemplateHaskellPackage ==. tests,
          MonoidSpecTemplateHaskellKind ==. ComponentKindTest,
          MonoidSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc MonoidSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(monoidSpecMadeClassName m, monoidSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> monoidSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (monoidSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (monoidSpecMadeTypeHead m) [] "`Test.Syd.Validity`" (moduleRefModule (monoidSpecMadeModuleRef m)) pkg home, genValidInstanceFix (monoidSpecMadeTypeHead m) (moduleRefModule (monoidSpecMadeModuleRef m)) pkg home],
              findingScope = ScopeKeyOfDecl (monoidSpecMadeModuleRef m) (monoidSpecMadeDecl m),
              findingSpan = monoidSpecMadeSpan m,
              findingMessage = obligationMessage combinator (monoidSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

recordGenerated :: CompiledModules -> PackageName -> MonoidSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (monoidSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (monoidSpecMadeClassName m, monoidSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ MonoidSpecMadePackage ==. pkg,
          MonoidSpecMadeModuleRef ==. monoidSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          MonoidSpecMade
            { monoidSpecMadePackage = pkg,
              monoidSpecMadeModuleRef = monoidSpecTemplateHaskellModuleRef s,
              monoidSpecMadeKind = monoidSpecTemplateHaskellKind s,
              monoidSpecMadeSpan = wholeFileSpan file,
              monoidSpecMadeDecl = generatedInstanceDecl cls th,
              monoidSpecMadeClassName = cls,
              monoidSpecMadeTypeHead = th,
              monoidSpecMadeAuthor = InstanceAuthorTemplateHaskell
            }
    )
    (generatedInstances classes declared recorded)
