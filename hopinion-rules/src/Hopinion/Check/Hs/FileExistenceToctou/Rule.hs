{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.FileExistenceToctou.Rule (rule) where

import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Hs.FileExistenceToctou.Extract
import Hopinion.Check.Hs.FileExistenceToctou.Fact
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsFileExistenceToctou",
      ruleText = "Do not check that a path exists before acting on it: it can change in between.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> CheckResult
check mf _ exprs =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = Nothing,
          findingScope = existenceCheckScope ec,
          findingSpan = existenceCheckSpan ec,
          findingMessage = "This asks whether a path exists, rather than acting on it and handling what is there."
        }
    | ec <- existenceChecksOf mf exprs
    ]
