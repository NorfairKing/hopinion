{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.NoCustomShowRead.Rule (rule) where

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
    { ruleId = RuleId "HsNoCustomShowRead",
      ruleText = "Show and Read are derived, or their methods ignore the value.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckFromSource check)
    }

check :: ModuleContext -> ParsedModule -> CheckResult
check mf _ =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (fixFor mf cls (instanceFactType inst)),
          findingScope = instanceFactScope inst,
          findingSpan = instanceFactSpan inst,
          findingMessage =
            T.concat
              [ instanceFactClass inst,
                " ",
                unTypeHead (instanceFactType inst),
                " is written out."
              ]
        }
    | inst <- moduleContextInstances mf,
      instanceFactOrigin inst == InstanceOriginInstanceDecl InstanceMethodsUseArguments,
      Just cls <- [classNamed (instanceFactClass inst)]
    ]

-- | The two classes this rule is about, told apart because the fix for each
-- is different: a Show instance may hide a secret, and a Read instance is a
-- parser.
data Class
  = ClassShow
  | ClassRead

classNamed :: T.Text -> Maybe Class
classNamed = \case
  "Show" -> Just ClassShow
  "Read" -> Just ClassRead
  _ -> Nothing

fixFor :: ModuleContext -> Class -> TypeHead -> [String]
fixFor mf cls th =
  let typeName = T.unpack (unTypeHead th)
      quoted :: String -> String
      quoted s = concat ["`", s, "`"]
   in case cls of
        ClassShow ->
          [ unwords
              [ "If it is a secret, ignore the value:",
                concat [quoted (concat ["show _ = \"<", typeName, ">\""]), "."]
              ],
            unwords
              [ "Otherwise, move the text into",
                quoted (concat ["render", typeName, " :: ", typeName, " -> Text"]),
                "and use",
                concat [derivingOf StrategyStock mf "Show" th, "."]
              ]
          ]
        ClassRead ->
          [ unwords
              [ "Replace it with",
                quoted (concat ["parse", typeName, " :: Text -> Either ", typeName, "ParseError ", typeName]),
                "or",
                concat [derivingOf StrategyStock mf "Read" th, "."]
              ]
          ]
