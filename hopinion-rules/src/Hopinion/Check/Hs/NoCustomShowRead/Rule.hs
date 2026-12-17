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
                " is written out and uses the value."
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
              [ "If",
                quoted typeName,
                "holds a secret, such as a password, token or key, define only `show` or only `showsPrec` in",
                concat [quoted (unwords ["Show", typeName]), ","],
                "ignoring the value:",
                concat [quoted (concat ["show _ = \"<", typeName, ">\""]), "."]
              ],
            unwords
              [ "Give a secret inside",
                quoted typeName,
                "a newtype of its own with such an instance, and derive Show on",
                concat [quoted typeName, "."]
              ],
            unwords
              [ "Otherwise, move any text the instance produces for people or output into a function",
                concat [quoted (concat ["render", typeName, " :: ", typeName, " -> Text"]), ","],
                "call it where that text is used, and replace the instance with",
                derivingOf StrategyStock mf "Show" th
              ]
          ]
        ClassRead ->
          [ unwords
              [ "Delete",
                quoted (unwords ["Read", typeName]),
                "and, at each use of `read`, `reads` or `readMaybe` at",
                concat [quoted typeName, ","],
                "call a parser such as",
                quoted (concat ["parse", typeName, " :: Text -> Either ", typeName, "ParseError ", typeName]),
                "instead."
              ],
            unwords
              [ "If something needs the instance itself, replace it with",
                derivingOf StrategyStock mf "Read" th
              ]
          ]
