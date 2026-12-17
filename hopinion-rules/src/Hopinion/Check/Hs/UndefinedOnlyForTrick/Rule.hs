{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.UndefinedOnlyForTrick.Rule (rule) where

import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Hs.UndefinedOnlyForTrick.Extract
import Hopinion.Check.Hs.UndefinedOnlyForTrick.Fact
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsUndefinedOnlyForTrick",
      ruleText = "Use undefined only in the undefined trick.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> CheckResult
check ctx parsed exprs =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = Nothing,
          findingScope = strayUndefinedScope su,
          findingSpan = strayUndefinedSpan su,
          findingMessage = "An undefined that is not the right-hand side of the undefined trick."
        }
    | su <- strayUndefinedsOf ctx parsed exprs
    ]
