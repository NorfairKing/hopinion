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
        findingFix = fixLines (readerFix (variableFactName vf) source),
        findingScope = variableFactScope vf,
        findingSpan = variableFactSpan vf,
        findingMessage = T.pack (unwords [sourceSaying source, "read by hand with", concat [T.unpack (variableFactName vf), "."]])
      }
  | vf <- variablesNamedOf (map fst handReaders) ctx exprs,
    Just source <- [lookup (variableFactName vf) handReaders]
  ]
    ++ [ Finding
           { findingRule = ruleId rule,
             findingFix = fixLines (importFix parser (importSiteModule imp)),
             findingScope = scopeOf ctx (importSiteSpan imp),
             findingSpan = importSiteModuleSpan imp,
             findingMessage = T.pack (unwords ["An import of", T.unpack (unModuleKey (importSiteModule imp)), "to parse settings."])
           }
       | imp <- moduleContextImports ctx,
         parser <- take 1 [p | p <- otherParsers, otherParserRoot p `moduleIsWithin` importSiteModule imp]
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

-- | The other settings parsers, told apart because only one of them is a
-- dependency to remove: GetOpt is part of base.
data OtherParser
  = OtherParserOptparseApplicative
  | OtherParserGetOpt

otherParsers :: [OtherParser]
otherParsers = [OtherParserOptparseApplicative, OtherParserGetOpt]

-- | The root of the module hierarchy of another settings parser.
otherParserRoot :: OtherParser -> Text
otherParserRoot = \case
  OtherParserOptparseApplicative -> "Options.Applicative"
  OtherParserGetOpt -> "System.Console.GetOpt"

readerFix :: Text -> Source -> [String]
readerFix function source =
  [ unwords
      [ "Describe the setting in the program's opt-env-conf `Parser` instead of reading it with",
        concat ["`", T.unpack function, "`,"],
        "and add opt-env-conf to the component's dependencies, in package.yaml if the package uses hpack."
      ],
    case source of
      SourceArguments -> describeArgument
      SourceEnvironment -> "Add `env \"NAME\"` to the setting's builders, with the name of the variable that was read."
      SourceConfigurationFile -> "Add `conf \"name\"` to the setting's builders, with the key the file holds the value under, and read the file with `withYamlConfig` or `withConfigurableYamlConfig`.",
    runOnce
  ]

importFix :: OtherParser -> ModuleKey -> [String]
importFix parser imported =
  [ unwords
      [ "Remove this import of",
        concat ["`", T.unpack (unModuleKey imported), "`,"],
        "and describe each setting it parsed in the program's opt-env-conf `Parser` instead."
      ],
    describeArgument,
    case parser of
      OtherParserOptparseApplicative -> "Add opt-env-conf to the component's dependencies, in package.yaml if the package uses hpack, and remove optparse-applicative from them once nothing else uses it."
      OtherParserGetOpt -> "Add opt-env-conf to the component's dependencies, in package.yaml if the package uses hpack.",
    runOnce
  ]

describeArgument :: String
describeArgument = "For an argument, use `setting [argument, reader str, metavar \"NAME\", help \"...\"]` or `setting [option, long \"name\", reader str, help \"...\"]`."

runOnce :: String
runOnce = "Run the parser once, in the executable's entry point, with `runSettingsParser` or `runParser`, and pass the result down as a value."
