{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.NoStringError.Rule (rule) where

import qualified Data.Text as T
import GHC.Hs (GhcPs, LHsType)
import Hopinion.Check.Hs.NoStringError.Extract (errorSlotsOf)
import Hopinion.Check.Hs.NoStringError.Fact
import Hopinion.Check.ProseError.Extract (errorDeclsOf)
import Hopinion.Check.ProseError.Fact
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoStringError",
      ruleText = "An error is a type of its own, not a String.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [LHsType GhcPs] -> CheckResult
check mf parsed types = slotFindings mf types <> declFindings mf parsed

-- | A failure written into a type that carries one.
slotFindings :: ModuleContext -> [LHsType GhcPs] -> CheckResult
slotFindings mf types =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = Nothing,
          findingScope = errorSlotScope es,
          findingSpan = errorSlotSpan es,
          findingMessage =
            sentence
              [ "The error type of",
                T.unpack (errorSlotCarrier es),
                "is",
                name
              ]
        }
    | es <- errorSlotsOf mf types,
      Just name <- [proseErrorName (errorSlotError es)]
    ]

-- | A failure given a name of its own and nothing else.
declFindings :: ModuleContext -> ParsedModule -> CheckResult
declFindings mf parsed =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (declFix (T.unpack (errorDeclName ed))),
          findingScope = errorDeclScope ed,
          findingSpan = errorDeclSpan ed,
          findingMessage =
            sentence
              [ "The error type",
                T.unpack (errorDeclName ed),
                shapeSaying (errorDeclShape ed),
                name
              ]
        }
    | ed <- errorDeclsOf mf parsed,
      Just name <- [proseErrorName (errorDeclError ed)]
    ]

-- | A declaration already has the name the sum type takes, which is also the
-- prefix of its constructors and the name its rendering is called after.
declFix :: String -> [String]
declFix name =
  let quoted :: String -> String
      quoted s = concat ["`", s, "`"]
   in [ unwords
          [ "Replace the declaration of",
            quoted name,
            "with",
            concat [quoted (unwords ["data", name, "= ..."]), ","],
            "a sum type with one constructor per way to fail, each named",
            quoted name,
            "followed by the way it fails and holding values rather than a message."
          ],
        unwords ["Find the ways to fail at each `Left \"...\"` or `throwError \"...\"` that makes a", concat [quoted name, "."]],
        unwords ["A single way to fail can be one constructor named for it, such as", concat [quoted (unwords [concat [name, "Unparseable"], "Text"]), "."]],
        "Wrap a library's String failure at the call in a constructor named for what failed.",
        unwords
          [ "Render",
            quoted name,
            "to text with",
            concat [quoted (unwords [concat ["render", name], "::", name, "->", "Text"]), ","],
            "only where it is shown to a person."
          ]
      ]

-- | How a declaration holds its prose, which is what a reader has to undo.
shapeSaying :: ErrorDeclShape -> String
shapeSaying = \case
  ErrorDeclShapeSynonym -> "is"
  ErrorDeclShapeWrapper -> "wraps nothing but"

sentence :: [String] -> T.Text
sentence ws = T.pack (concat [unwords ws, "."])
