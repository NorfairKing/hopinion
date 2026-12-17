{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.NoCustomOrd.Rule (rule) where

import Data.Char (toLower)
import qualified Data.Text as T
import Hopinion.Check.Derive
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoCustomOrd",
      ruleText = "Ord is derived.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckFromSource check)
    }

check :: ModuleContext -> ParsedModule -> CheckResult
check mf _ =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (fixFor mf (instanceFactType inst)),
          findingScope = instanceFactScope inst,
          findingSpan = instanceFactSpan inst,
          findingMessage =
            T.concat ["Ord ", unTypeHead (instanceFactType inst), " is written out."]
        }
    | inst <- moduleContextInstances mf,
      originIsWrittenOut (instanceFactOrigin inst),
      instanceFactClass inst == "Ord"
    ]

fixFor :: ModuleContext -> TypeHead -> [String]
fixFor mf th =
  let typeName = T.unpack (unTypeHead th)
      projection = case typeName of
        first : rest -> concat [toLower first : rest, "Priority"]
        [] -> "priority"
      comparison = concat ["compare", typeName, "Priority"]
   in [ concat ["If it orders by constructor and then by fields from left to right, replace it with ", derivingOf StrategyNewtypeThroughField mf "Ord" th, "."],
        unwords
          [ "Otherwise, move the order into",
            concat ["`", projection, "`"],
            "or",
            concat ["`", comparison, " :: ", typeName, " -> ", typeName, " -> Ordering`,"],
            "use that with `sortOn` or `sortBy`, and derive Ord or drop it."
          ],
        "Key a `Map` or `Set` that relied on the order by the projection instead."
      ]
