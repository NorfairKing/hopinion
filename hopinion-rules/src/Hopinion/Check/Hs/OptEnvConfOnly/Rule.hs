{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.OptEnvConfOnly.Rule (rule) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Hs.OptEnvConfOnly.Extract
import Hopinion.Check.Hs.OptEnvConfOnly.Fact
import Hopinion.Facts.Component (ComponentKind (..))
import Hopinion.Facts.Decl (ImportSite (..))
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Package (PackageRole (..))
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsOptEnvConfOnly",
      ruleText = "Settings are parsed with opt-env-conf.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> CheckResult
check ctx _ exprs =
  findingsResult $
    if isProgramCode ctx then findingsIn ctx exprs else []

-- | Whether the module belongs to a program, whose settings are what this rule
-- is about.
--
-- A test suite has no settings parser for a setting to go in, and neither has a
-- gen package, which holds what test suites share: what they read of the
-- environment is what the build and the test itself set up for them.
--
-- [check:ref TestCode]
isProgramCode :: ModuleContext -> Bool
isProgramCode ctx = case moduleContextPackageRole ctx of
  PackageRoleGen -> False
  PackageRoleMain -> case moduleContextComponent ctx of
    ComponentKindTest -> False
    ComponentKindLib -> True
    ComponentKindApp -> True
    ComponentKindBench -> True

findingsIn :: ModuleContext -> [LHsExpr GhcPs] -> [Finding]
findingsIn ctx exprs =
  [ Finding
      { findingRule = ruleId rule,
        findingFix = fixLines [readerFix source],
        findingScope = variableFactScope vf,
        findingSpan = variableFactSpan vf,
        findingMessage = T.pack (unwords [sourceSaying source, "read by hand with", concat [T.unpack (variableFactName vf), "."]])
      }
  | vf <- variablesNamedOf (map fst handReaders) ctx exprs,
    Just source <- [lookup (variableFactName vf) handReaders]
  ]
    ++ [ Finding
           { findingRule = ruleId rule,
             findingFix = fixLines [optionFix],
             findingScope = scopeOf ctx (importSiteSpan imp),
             findingSpan = importSiteModuleSpan imp,
             findingMessage = T.concat ["An import of ", unModuleKey (importSiteModule imp), "."]
           }
       | imp <- moduleContextImports ctx,
         any (`moduleIsWithin` importSiteModule imp) otherParserRoots
       ]

-- | Where a setting read by hand comes from, told apart because opt-env-conf
-- describes each with a builder of its own.
data Source
  = SourceArguments
  | SourceEnvironment
  | SourceConfigurationFile

sourceSaying :: Source -> String
sourceSaying = \case
  SourceArguments -> "Arguments"
  SourceEnvironment -> "The environment"
  SourceConfigurationFile -> "A configuration file"

-- | The functions that read a source of settings without opt-env-conf, and
-- which source each one reads.
--
-- Only those that read, so that @withArgs@ and @setEnv@, which a test uses to
-- run a program under some settings, stay allowed.
handReaders :: [(Text, Source)]
handReaders =
  [ ("getArgs", SourceArguments),
    ("getEnv", SourceEnvironment),
    ("lookupEnv", SourceEnvironment),
    ("getEnvironment", SourceEnvironment),
    ("getEnvDefault", SourceEnvironment),
    ("decodeFileThrow", SourceConfigurationFile),
    ("decodeFileEither", SourceConfigurationFile),
    ("decodeFileWithWarnings", SourceConfigurationFile),
    ("loadYamlSettings", SourceConfigurationFile),
    ("loadYamlSettingsArgs", SourceConfigurationFile)
  ]

-- | The roots of the module hierarchies of the other settings parsers.
otherParserRoots :: [Text]
otherParserRoots = ["Options.Applicative", "System.Console.GetOpt"]

readerFix :: Source -> String
readerFix = \case
  SourceArguments -> optionFix
  SourceEnvironment -> "Use `setting [env \"NAME\", reader str, help \"...\"]` in the opt-env-conf `Parser` instead."
  SourceConfigurationFile -> "Use `setting [conf \"name\", help \"...\"]` in the opt-env-conf `Parser` instead, with `withYamlConfig` to read the file."

optionFix :: String
optionFix = "Use `setting [option, long \"name\", reader str, help \"...\"]` in the opt-env-conf `Parser` instead."
