{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.NoCustomEq.Rule (rule) where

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
    { ruleId = RuleId "HsNoCustomEq",
      ruleText = "Eq is derived.",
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
            T.concat ["Eq ", unTypeHead (instanceFactType inst), " is written out."]
        }
    | inst <- moduleContextInstances mf,
      originIsWrittenOut (instanceFactOrigin inst),
      instanceFactClass inst == "Eq"
    ]

fixFor :: ModuleContext -> TypeHead -> [String]
fixFor mf th =
  let typeName = T.unpack (unTypeHead th)
      comparison = concat ["same", typeName, "Name"]
   in [ unwords
          [ concat ["If `Eq ", typeName, "` compares every field, delete it and write"],
            derivingOf StrategyNewtypeThroughField mf "Eq" th
          ],
        unwords
          [ "Otherwise, also write its comparison as a function named for what it compares, such as",
            concat ["`", comparison, " :: ", typeName, " -> ", typeName, " -> Bool`,"],
            "and use it wherever the old meaning is needed:",
            "`==` becomes a call to it,",
            concat ["`elem x` becomes `any (", comparison, " x)`,"],
            "and `nub`, `group` and `delete` become `nubBy`, `groupBy` and `deleteBy`."
          ],
        unwords
          [ concat ["If a field of `", typeName, "` has no Eq instance,"],
            "use only the named function and derive nothing."
          ]
      ]
