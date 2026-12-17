{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

module Hopinion.Check.Hs.OneLetPerBinding.Rule (rule) where

import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Hs.OneLetPerBinding.Extract
import Hopinion.Check.Hs.OneLetPerBinding.Fact
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsOneLetPerBinding",
      ruleText = "Write one let statement per binding in a do-block.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> CheckResult
check mf _ exprs =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (fixFor (crowdedLetBinders cl)),
          findingScope = crowdedLetScope cl,
          findingSpan = crowdedLetSpan cl,
          findingMessage = messageFor (crowdedLetBindings cl)
        }
    | cl <- crowdedLetsOf mf exprs
    ]

fixFor :: [[Text]] -> [String]
fixFor binders =
  let quoted :: Text -> String
      quoted t = concat ["`", T.unpack t, "`"]
      binding :: [Text] -> String
      binding = \case
        [name] -> quoted name
        [] -> "the binding that names nothing"
        names -> unwords ["the pattern binding of", listed (map quoted names)]
      -- A pattern binding's own "and" would read as the end of the list
      -- unless the list puts a comma before its last item.
      bindings :: String
      bindings = case reverse (map binding binders) of
        final : earlier@(_ : _)
          | any ((/= 1) . length) binders -> concat [intercalate ", " (reverse earlier), ", and ", final]
        items -> listed (reverse items)
   in [ unwords
          [ "Split the let statement into one let statement for each of",
            concat [bindings, ","],
            "putting each after every binding it uses."
          ],
        "Keep each binding's type signature in the let statement of the binding it is for.",
        "If two of the bindings use each other, bind them in a let expression instead, or suppress the finding and say why."
      ]

-- | Items in a sentence: @a@, @a and b@, @a, b and c@.
listed :: [String] -> String
listed items = case reverse items of
  [] -> ""
  [only] -> only
  final : earlier -> unwords [intercalate ", " (reverse earlier), "and", final]

messageFor :: Word -> Text
messageFor bindings =
  T.concat ["A let statement of ", T.pack (show @Word bindings), " bindings."]
