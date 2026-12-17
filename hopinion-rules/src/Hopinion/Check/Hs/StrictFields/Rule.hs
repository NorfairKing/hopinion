{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

module Hopinion.Check.Hs.StrictFields.Rule (rule) where

import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, HsDataDefn)
import Hopinion.Check.Hs.StrictFields.Extract
import Hopinion.Check.Hs.StrictFields.Fact
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsStrictFields",
      ruleText = "Make every field of a data type strict.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [HsDataDefn GhcPs] -> CheckResult
check mf parsed defns =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (fixFor lf),
          findingScope = lazyFieldScope lf,
          findingSpan = lazyFieldSpan lf,
          findingMessage = messageFor (lazyFieldName lf)
        }
    | lf <- lazyFieldsOf mf parsed defns
    ]

fixFor :: LazyField -> [String]
fixFor lf =
  let quoted :: Text -> String
      quoted t = concat ["`", T.unpack t, "`"]
      (field, it) = case lazyFieldName lf of
        LazyFieldNameRecord (name :| []) -> (unwords ["the field", quoted name], "it")
        LazyFieldNameRecord names ->
          ( unwords ["the fields", intercalate ", " (map quoted (NE.init names)), "and", quoted (NE.last names)],
            "them"
          )
        LazyFieldNamePositional constructor position ->
          (unwords ["field", show @Word position, "of", quoted constructor], "it")
   in [ case lazyFieldBecause lf of
          LazyBecauseUnmarked -> concat ["Write `!` directly before the type of ", field, "."]
          LazyBecauseTilde -> concat ["Delete the `~` before the type of ", field, ", which StrictData then makes strict."],
        unwords ["Keep", field, "lazy only if something needs", it, "to be, such as a value defined in terms of itself, or one that is expensive and often never read."],
        unwords ["In that case, suppress the finding and say in the suppression what needs", it, "to be lazy."]
      ]

messageFor :: LazyFieldName -> Text
messageFor = \case
  LazyFieldNameRecord (name :| []) ->
    T.concat ["The field ", name, " is lazy."]
  LazyFieldNameRecord names ->
    T.concat ["The fields ", T.intercalate ", " (NE.toList names), " are lazy."]
  LazyFieldNamePositional constructor position ->
    T.concat ["Field ", T.pack (show @Word position), " of ", constructor, " is lazy."]
