{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.OptEnvConfOnly.Rule (rule) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Hs.OptEnvConfOnly.Extract
import Hopinion.Check.Hs.OptEnvConfOnly.Fact
import Hopinion.Facts.Decl (ImportSite (..))
import Hopinion.Facts.Module
import Hopinion.Facts.Name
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
  findingsResult
    ( [ Finding
          { findingRule = ruleId rule,
            findingScope = variableFactScope vf,
            findingSpan = variableFactSpan vf,
            findingMessage = T.pack (unwords [T.unpack source, "read by hand with", concat [T.unpack (variableFactName vf), "."]])
          }
      | vf <- variablesNamedOf (map fst handReaders) ctx exprs,
        Just source <- [lookup (variableFactName vf) handReaders]
      ]
        ++ [ Finding
               { findingRule = ruleId rule,
                 findingScope = scopeOf ctx (importSiteSpan imp),
                 findingSpan = importSiteModuleSpan imp,
                 findingMessage = T.pack (unwords ["An import of", T.unpack (unModuleKey (importSiteModule imp)), "to parse settings."])
               }
           | imp <- moduleContextImports ctx,
             any (`moduleIsWithin` importSiteModule imp) otherParsers
           ]
    )

-- | The functions that read a source of settings without opt-env-conf, and
-- which source each one reads.
--
-- Only those that read, so that @withArgs@ and @setEnv@, which a test uses to
-- run a program under some settings, stay allowed.
handReaders :: [(Text, Text)]
handReaders =
  [ ("getArgs", "Arguments"),
    ("getEnv", "The environment"),
    ("lookupEnv", "The environment"),
    ("getEnvironment", "The environment"),
    ("getEnvDefault", "The environment"),
    ("decodeFileThrow", "A configuration file"),
    ("decodeFileEither", "A configuration file"),
    ("decodeFileWithWarnings", "A configuration file"),
    ("loadYamlSettings", "A configuration file"),
    ("loadYamlSettingsArgs", "A configuration file")
  ]

-- | The roots of the module hierarchies of other settings parsers.
otherParsers :: [Text]
otherParsers =
  [ "Options.Applicative",
    "System.Console.GetOpt"
  ]
