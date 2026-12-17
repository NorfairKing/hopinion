{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.LambdaCase.Rule (rule) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, HsBind)
import Hopinion.Check.Hs.LambdaCase.Extract
import Hopinion.Check.Hs.LambdaCase.Fact
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsLambdaCase",
      ruleText = "Use \\case rather than naming an argument to take it apart.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [HsBind GhcPs] -> CheckResult
check mf _ binds =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (fixFor ca),
          findingScope = casedArgumentScope ca,
          findingSpan = casedArgumentSpan ca,
          findingMessage = messageFor (casedArgumentShape ca)
        }
    | ca <- casedArgumentsOf mf binds
    ]

messageFor :: ArgumentShape -> Text
messageFor = \case
  ArgumentShapeNamedThenCased _ -> "The last argument is only cased on."
  ArgumentShapeSplitOverEquations _ -> "One equation per pattern."

fixFor :: CasedArgument -> [String]
fixFor ca =
  let function = T.unpack (casedArgumentFunction ca)
      quoted :: String -> String
      quoted s = concat ["`", s, "`"]
   in [ case casedArgumentShape ca of
          ArgumentShapeNamedThenCased argument ->
            unwords
              [ "Drop the argument",
                quoted (T.unpack argument),
                "and replace",
                quoted (unwords ["case", T.unpack argument, "of"]),
                "with",
                concat [quoted "\\case", "."]
              ]
          ArgumentShapeSplitOverEquations leading ->
            unwords
              [ "Write",
                quoted (unwords (function : map T.unpack leading ++ ["=", "\\case"])),
                "with one alternative per equation."
              ]
      ]
