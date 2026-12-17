{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | [check:ref GenValidInGenPackage]
module Hopinion.Check.Package.GenValidInGenPackage.Rule (rule, GeneratorFact (..)) where

import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import Hopinion.Compiled (CompiledModules)
import Hopinion.Facts.Component
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Package
import Hopinion.Facts.Place
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

-- | This rule's table, defined here because this rule is the only thing that
-- writes it and the only thing that reads it.
--
-- One row per module that has a generator, which is all this reports on: the
-- fix is to move the module's generators rather than each instance separately,
-- so only the first instance of a module is written.
share
  [mkPersist sqlSettings, mkMigrate "generatorMigration"]
  [persistLowerCase|
GeneratorFact
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    decl DeclName
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsGenValidInGenPackage",
      ruleText = "A GenValid instance lives in the matching -gen package.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = generatorMigration,
              packageCheckCarry = ModuleCarryFromContext carry,
              packageCheckFindings = findings
            }
    }

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx =
  case [i | i <- moduleContextInstances ctx, instanceFactClass i == "GenValid"] of
    [] -> pure ()
    (i : _) ->
      insert_
        GeneratorFact
          { generatorFactPackage = pkg,
            generatorFactModuleRef = moduleContextRef ctx,
            generatorFactKind = moduleContextComponent ctx,
            generatorFactSpan = instanceFactSpan i,
            generatorFactDecl = declOf (instanceFactScope i)
          }
  where
    declOf = \case
      ScopeKeyOfDecl _ d -> d
      ScopeKeyOfFile _ -> DeclName ""
      ScopeKeyOfImport _ _ -> DeclName ""

-- | A generator in the library of a package whose role is main, which is the
-- whole rule as one query. A gen package is where generators belong, so joining
-- the envelope's own table for the role is what makes it the one package this
-- says nothing about.
--
-- Nothing here asks the compiler anything: an instance in the wrong package is
-- one that is written down, and where it is written is all of this.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg _ = do
  generators <-
    select
      ( do
          (g :& p) <-
            from
              ( table @GeneratorFact
                  `innerJoin` table @StoredPackage
                    `on` (\(g :& p) -> g ^. GeneratorFactPackage ==. p ^. StoredPackageName)
              )
          where_ (g ^. GeneratorFactPackage ==. val pkg)
          where_ (g ^. GeneratorFactKind ==. val ComponentKindLib)
          where_ (p ^. StoredPackageRole ==. val PackageRoleMain)
          orderBy [asc (g ^. GeneratorFactModuleRef)]
          pure g
      )
  -- Only the name, which is the convention's: during the package phase the
  -- store need not hold the gen package yet, so whether it exists is not
  -- known here.
  gen <- genPackageName <$> genPackageFor pkg
  pure (findingsResult (map (findingFor gen . entityVal) generators))

findingFor :: PackageName -> GeneratorFact -> Finding
findingFor gen g =
  Finding
    { findingRule = ruleId rule,
      findingFix = fixLines (fixFor gen (moduleRefModule (generatorFactModuleRef g))),
      findingScope =
        ScopeKeyOfDecl (generatorFactModuleRef g) (generatorFactDecl g),
      findingSpan = generatorFactSpan g,
      findingMessage =
        T.concat
          [ "A GenValid instance in ",
            unPackageName (generatorFactPackage g),
            "'s library."
          ]
    }

fixFor :: PackageName -> ModuleKey -> [String]
fixFor genPackage m =
  let quoted :: Text -> String
      quoted t = concat ["`", T.unpack t, "`"]
      genModule = T.pack (concat [T.unpack (unModuleKey m), ".Gen"])
   in [ unwords
          [ "Move the GenValid instances and their generators to",
            quoted genModule,
            "in",
            concat [quoted (unPackageName genPackage), ","],
            "starting it with `{-# OPTIONS_GHC -Wno-orphans #-}`."
          ],
        "Leave the Validity instances."
      ]

genPackageName :: GenPackage -> PackageName
genPackageName = \case
  GenPackage gen -> gen
  GenPackageNone gen -> gen
