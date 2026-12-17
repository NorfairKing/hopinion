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
   in [ concat ["Derive `Eq ", typeName, "` first."],
        unwords
          [ concat ["If `Ord ", typeName, "` orders by constructor and then by fields from left to right, delete it and write"],
            derivingOf StrategyNewtypeThroughField mf "Ord" th
          ],
        unwords
          [ "Otherwise, also write its order as a projection, such as",
            concat ["`", projection, "`,"],
            "or a function, such as",
            concat ["`", comparison, " :: ", typeName, " -> ", typeName, " -> Ordering`,"],
            "and use it wherever the old order is needed:",
            concat ["`sortOn ", projection, "` or `sortBy ", comparison, "`,"],
            "and likewise `insertBy`."
          ],
        unwords
          [ "For the largest or smallest by that order, import `Data.Foldable1` qualified as `F1` and use",
            concat ["`F1.maximumBy ", comparison, "`"],
            "or",
            concat ["`F1.minimumBy ", comparison, "`"],
            "on a `NonEmpty`, and handle the empty case first when the container can be empty, such as with `nonEmpty`."
          ],
        unwords
          [ "Key a `Map` or `Set` that relied on the old order on the projection instead:",
            concat ["`Set ", typeName, "` becomes `Map Int ", typeName, "` for a projection to `Int`."]
          ],
        "For any other custom order on a key, ask."
      ]
