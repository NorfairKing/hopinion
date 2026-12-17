{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.PersistSpecPerPersistField.Rule (rule) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (InstanceAuthor (..), TemplateHaskellUse (..))
import Hopinion.Check.Project.PersistSpecPerPersistField.Fact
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
    { ruleId = RuleId "TestPersistSpecPerPersistField",
      ruleText =
        "PersistField obliges persistSpec @T in the gen package's test suite.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = persistSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "PersistField" :| []

combinator :: Text
combinator = "persistSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          PersistSpecMade
            { persistSpecMadePackage = pkg,
              persistSpecMadeModuleRef = moduleContextRef ctx,
              persistSpecMadeKind = moduleContextComponent ctx,
              persistSpecMadeSpan = instanceFactSpan inst,
              persistSpecMadeDecl = instanceDecl inst,
              persistSpecMadeClassName = instanceFactClass inst,
              persistSpecMadeTypeHead = instanceFactType inst,
              persistSpecMadeAuthor = instanceAuthorOf inst
            }
    )
    (obligatingInstances classes ctx)
  case moduleContextComponent ctx of
    ComponentKindLib ->
      mapM_
        ( \th ->
            insert_
              PersistSpecTypeWritten
                { persistSpecTypeWrittenPackage = pkg,
                  persistSpecTypeWrittenTypeHead = th
                }
        )
        (typesDeclared ctx)
    ComponentKindApp -> pure ()
    ComponentKindTest -> pure ()
    ComponentKindBench -> pure ()
  mapM_
    ( \th ->
        insert_
          PersistSpecMet
            { persistSpecMetPackage = pkg,
              persistSpecMetKind = moduleContextComponent ctx,
              persistSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          PersistSpecTemplateHaskell
            { persistSpecTemplateHaskellPackage = pkg,
              persistSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              persistSpecTemplateHaskellKind = moduleContextComponent ctx,
              persistSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              persistSpecTemplateHaskellUse = use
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
      [ PersistSpecTemplateHaskellPackage ==. pkg,
        PersistSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc PersistSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  written <-
    map (persistSpecTypeWrittenTypeHead . entityVal)
      <$> selectList [PersistSpecTypeWrittenPackage ==. pkg] []
  -- A generated instance on a type the splice generated too, such as the
  -- PersistField persistent's mkPersist writes for every table's record and
  -- Key, is the generator's to test; one on a type the package wrote, such as
  -- derivePersistField's, or one the source derived, is a choice the package
  -- made.
  let obliges :: PersistSpecMade -> Bool
      obliges m = case persistSpecMadeAuthor m of
        InstanceAuthorPerson -> True
        InstanceAuthorDeriving -> True
        InstanceAuthorTemplateHaskell -> persistSpecMadeTypeHead m `elem` written
  made <-
    filter obliges . map entityVal
      <$> selectList
        [ PersistSpecMadePackage ==. pkg,
          PersistSpecMadeKind ==. ComponentKindLib
        ]
        [Asc PersistSpecMadeModuleRef, Asc PersistSpecMadeId]
  met <-
    map (persistSpecMetTypeHead . entityVal)
      <$> selectList
        [ PersistSpecMetPackage ==. tests,
          PersistSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . persistSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ PersistSpecTemplateHaskellPackage ==. tests,
          PersistSpecTemplateHaskellKind ==. ComponentKindTest,
          PersistSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc PersistSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(persistSpecMadeClassName m, persistSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> persistSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (persistSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (persistSpecMadeTypeHead m) [] "`Test.Syd.Validity.Persist`" (moduleRefModule (persistSpecMadeModuleRef m)) pkg home, "Add `genvalidity-sydtest-persistent` to the dependencies of that test suite if it is not there yet.", genValidInstanceFix (persistSpecMadeTypeHead m) (moduleRefModule (persistSpecMadeModuleRef m)) pkg home],
              findingScope = ScopeKeyOfDecl (persistSpecMadeModuleRef m) (persistSpecMadeDecl m),
              findingSpan = persistSpecMadeSpan m,
              findingMessage = obligationMessage combinator (persistSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

recordGenerated :: CompiledModules -> PackageName -> PersistSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (persistSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (persistSpecMadeClassName m, persistSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ PersistSpecMadePackage ==. pkg,
          PersistSpecMadeModuleRef ==. persistSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          PersistSpecMade
            { persistSpecMadePackage = pkg,
              persistSpecMadeModuleRef = persistSpecTemplateHaskellModuleRef s,
              persistSpecMadeKind = persistSpecTemplateHaskellKind s,
              persistSpecMadeSpan = wholeFileSpan file,
              persistSpecMadeDecl = generatedInstanceDecl cls th,
              persistSpecMadeClassName = cls,
              persistSpecMadeTypeHead = th,
              persistSpecMadeAuthor = InstanceAuthorTemplateHaskell
            }
    )
    (generatedInstances classes declared recorded)
