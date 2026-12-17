{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | [check:ref ObligationPipeline]
module Hopinion.Check.Project.JsonSpecPerJsonType.Rule (rule) where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Database.Persist (Entity (..), SelectOpt (..), insert_, selectList, (==.))
import Hopinion.Check.Obligation
import Hopinion.Check.Obligation.Fact (InstanceAuthor (..), TemplateHaskellUse (..))
import Hopinion.Check.Project.JsonSpecPerJsonType.Fact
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
    { ruleId = RuleId "TestJsonSpecPerJsonType",
      ruleText =
        "ToJSON and FromJSON oblige jsonSpec @T in the gen package's test suite.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = jsonSpecMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

classes :: NonEmpty Text
classes = "ToJSON" :| ["FromJSON"]

combinator :: Text
combinator = "jsonSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_
    ( \inst ->
        insert_
          JsonSpecMade
            { jsonSpecMadePackage = pkg,
              jsonSpecMadeModuleRef = moduleContextRef ctx,
              jsonSpecMadeKind = moduleContextComponent ctx,
              jsonSpecMadeSpan = instanceFactSpan inst,
              jsonSpecMadeDecl = instanceDecl inst,
              jsonSpecMadeClassName = instanceFactClass inst,
              jsonSpecMadeTypeHead = instanceFactType inst,
              jsonSpecMadeAuthor = instanceAuthorOf inst
            }
    )
    (obligatingInstances classes ctx)
  case moduleContextComponent ctx of
    ComponentKindLib ->
      mapM_
        ( \th ->
            insert_
              JsonSpecTypeWritten
                { jsonSpecTypeWrittenPackage = pkg,
                  jsonSpecTypeWrittenTypeHead = th
                }
        )
        (typesDeclared ctx)
    ComponentKindApp -> pure ()
    ComponentKindTest -> pure ()
    ComponentKindBench -> pure ()
  mapM_
    ( \th ->
        insert_
          JsonSpecMet
            { jsonSpecMetPackage = pkg,
              jsonSpecMetKind = moduleContextComponent ctx,
              jsonSpecMetTypeHead = th
            }
    )
    (combinatorCalls combinator ctx)
  let generates :: TemplateHaskellUse -> Carry
      generates use =
        insert_
          JsonSpecTemplateHaskell
            { jsonSpecTemplateHaskellPackage = pkg,
              jsonSpecTemplateHaskellModuleRef = moduleContextRef ctx,
              jsonSpecTemplateHaskellKind = moduleContextComponent ctx,
              jsonSpecTemplateHaskellFile = StoredPath (moduleContextPath ctx),
              jsonSpecTemplateHaskellUse = use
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
      [ JsonSpecTemplateHaskellPackage ==. pkg,
        JsonSpecTemplateHaskellKind ==. ComponentKindLib
      ]
      [Asc JsonSpecTemplateHaskellModuleRef]
  mapM_ (recordGenerated compiled pkg . entityVal) generating
  home <- genPackageFor pkg
  let tests = testedIn pkg home
  written <-
    map (jsonSpecTypeWrittenTypeHead . entityVal)
      <$> selectList [JsonSpecTypeWrittenPackage ==. pkg] []
  -- A generated instance on a type the splice generated too, such as the ToJSON
  -- persistent's mkPersist writes for every table's Key, is the generator's to
  -- test; one on a type the package wrote, or one the source derived, is a
  -- choice the package made.
  let obliges :: JsonSpecMade -> Bool
      obliges m = case jsonSpecMadeAuthor m of
        InstanceAuthorPerson -> True
        InstanceAuthorDeriving -> True
        InstanceAuthorTemplateHaskell -> jsonSpecMadeTypeHead m `elem` written
  made <-
    filter obliges . map entityVal
      <$> selectList
        [ JsonSpecMadePackage ==. pkg,
          JsonSpecMadeKind ==. ComponentKindLib
        ]
        [Asc JsonSpecMadeModuleRef, Asc JsonSpecMadeId]
  met <-
    map (jsonSpecMetTypeHead . entityVal)
      <$> selectList
        [ JsonSpecMetPackage ==. tests,
          JsonSpecMetKind ==. ComponentKindTest
        ]
        []
  splicing <-
    map (unStoredPath . jsonSpecTemplateHaskellFile . entityVal)
      <$> selectList
        [ JsonSpecTemplateHaskellPackage ==. tests,
          JsonSpecTemplateHaskellKind ==. ComponentKindTest,
          JsonSpecTemplateHaskellUse ==. TemplateHaskellUseSplices
        ]
        [Asc JsonSpecTemplateHaskellModuleRef]
  let unmet =
        [ m
        | th <-
            unmetTypeHeads
              classes
              [(jsonSpecMadeClassName m, jsonSpecMadeTypeHead m) | m <- made]
              met,
          Just m <- [find (\x -> jsonSpecMadeTypeHead x == th) made]
        ]
  reportable <-
    filterM
      (\m -> not <$> liftIO (anyGeneratesUseOf combinator (jsonSpecMadeTypeHead m) splicing compiled))
      unmet
  pure
    ( findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines [obligationFix combinator (jsonSpecMadeTypeHead m) [] "`Test.Syd.Validity.Aeson`" (moduleRefModule (jsonSpecMadeModuleRef m)) pkg home, genValidInstanceFix (jsonSpecMadeTypeHead m) (moduleRefModule (jsonSpecMadeModuleRef m)) pkg home],
              findingScope = ScopeKeyOfDecl (jsonSpecMadeModuleRef m) (jsonSpecMadeDecl m),
              findingSpan = jsonSpecMadeSpan m,
              findingMessage = obligationMessage combinator (jsonSpecMadeTypeHead m) pkg home
            }
        | m <- reportable
        ]
    )

recordGenerated :: CompiledModules -> PackageName -> JsonSpecTemplateHaskell -> Query ()
recordGenerated compiled pkg s = do
  let file = unStoredPath (jsonSpecTemplateHaskellFile s)
  declared <- liftIO (declaredInstancesOf file compiled)
  recorded <-
    map ((\m -> (jsonSpecMadeClassName m, jsonSpecMadeTypeHead m)) . entityVal)
      <$> selectList
        [ JsonSpecMadePackage ==. pkg,
          JsonSpecMadeModuleRef ==. jsonSpecTemplateHaskellModuleRef s
        ]
        []
  mapM_
    ( \(cls, th) ->
        insert_
          JsonSpecMade
            { jsonSpecMadePackage = pkg,
              jsonSpecMadeModuleRef = jsonSpecTemplateHaskellModuleRef s,
              jsonSpecMadeKind = jsonSpecTemplateHaskellKind s,
              jsonSpecMadeSpan = wholeFileSpan file,
              jsonSpecMadeDecl = generatedInstanceDecl cls th,
              jsonSpecMadeClassName = cls,
              jsonSpecMadeTypeHead = th,
              jsonSpecMadeAuthor = InstanceAuthorTemplateHaskell
            }
    )
    (generatedInstances classes declared recorded)
