{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | [check:ref GenValidInGenPackage]
module Hopinion.Check.Package.GenValidInGenPackage (rule, GeneratorFact (..)) where

import Database.Persist
import Database.Persist.TH
import Hopinion.Compiled (CompiledModules)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Store

-- | This rule's table, defined here because this rule is the only thing that
-- writes it and the only thing that reads it.
--
-- One generator per module, which is all this reports on: the fix is to move
-- the module's generators rather than each instance separately, so a second row
-- would be a row nothing looks at. Keying on the module is what says so. It is
-- also what lets two packages' stores be combined by copying, since no two
-- packages can produce the same key.
share
  [mkPersist sqlSettings, mkMigrate "generatorMigration"]
  [persistLowerCase|
GeneratorFact
    package PackageName
    component ComponentName
    module ModuleKey
    kind ComponentKind
    file RelPath
    startLine Int
    startCol Int
    endLine Int
    endCol Int
    decl DeclName
    Primary package component module
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = HsGenValidInGenPackage,
      ruleClass = ClassError,
      ruleGuide = GuideRef "haskell-style.md" "Put generators (like GenValid instances) in the <package>-gen package",
      ruleText =
        "A GenValid instance in a package's own library gets compiled into the\
        \ executable. Move it to the matching -gen package.",
      ruleImpl =
        PackageRule
          PackageCheck
            { packageCheckMigration = generatorMigration,
              packageCheckCarry = carry,
              packageCheckFindings = findings
            }
    }

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx =
  case [i | i <- moduleContextInstances ctx, instanceFactClass i == "GenValid"] of
    [] -> pure ()
    (i : _) ->
      let sp = instanceFactSpan i
       in repsert
            (GeneratorFactKey pkg (moduleContextComponentName ctx) (moduleContextModule ctx))
            GeneratorFact
              { generatorFactPackage = pkg,
                generatorFactComponent = moduleContextComponentName ctx,
                generatorFactModule = moduleContextModule ctx,
                generatorFactKind = moduleContextComponent ctx,
                generatorFactFile = spanFile sp,
                generatorFactStartLine = positionLine (spanStart sp),
                generatorFactStartCol = positionCol (spanStart sp),
                generatorFactEndLine = positionLine (spanEnd sp),
                generatorFactEndCol = positionCol (spanEnd sp),
                generatorFactDecl = declOf (instanceFactScope i)
              }
  where
    declOf sk = case sk of
      ScopeOfDecl _ d -> d
      ScopeOfFile _ -> DeclName ""

-- | A gen package is where generators belong, so it is the one package this
-- says nothing about.
--
-- Nothing here asks the compiler anything: an instance in the wrong package is
-- one that is written down, and where it is written is the whole rule.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg _ = do
  role <- packageRoleOf pkg
  case role of
    Just RoleGen -> pure noResult
    _ -> do
      rows <-
        selectList
          [GeneratorFactPackage ==. pkg, GeneratorFactKind ==. ComponentLib]
          [Asc GeneratorFactModule]
      pure (findingsResult (map (findingFor . entityVal) rows))

findingFor :: GeneratorFact -> Finding
findingFor g =
  Finding
    { findingRule = HsGenValidInGenPackage,
      findingScope =
        ScopeOfDecl
          ModuleRef
            { moduleRefComponent = generatorFactComponent g,
              moduleRefModule = generatorFactModule g
            }
          (generatorFactDecl g),
      findingSpan =
        Span
          { spanFile = generatorFactFile g,
            spanStart = Position {positionLine = generatorFactStartLine g, positionCol = generatorFactStartCol g},
            spanEnd = Position {positionLine = generatorFactEndLine g, positionCol = generatorFactEndCol g}
          },
      findingMessage = "A GenValid instance outside a -gen package."
    }
