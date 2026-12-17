{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.TestOneSpecPerFile.Rule (rule) where

import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Check.Hs.TestOneSpecPerFile.Extract (exportListOf, headerNameOf)
import Hopinion.Check.Hs.TestOneSpecPerFile.Fact
import Hopinion.Facts.Module
import Hopinion.Facts.Name (ModuleKey (..))
import Hopinion.Facts.Place
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsTestOneSpecPerFile",
      ruleText = "A test file exports exactly (spec).",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckFromSource check)
    }

check :: ModuleContext -> ParsedModule -> CheckResult
check ctx parsed
  | not (moduleContextIsSpecFile ctx) = noResult
  | otherwise = case exportListOf ctx parsed of
      ExportListNone ->
        finding (wholeFileSpan (moduleContextPath ctx)) "No export list." []
      ExportList sp exported
        | exported == [specExport] -> noResult
        | otherwise -> finding sp (exportsInstead exported) exported
  where
    finding :: Span -> Text -> [Text] -> CheckResult
    finding sp message exported =
      findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = fixLines (fixFor (fromMaybe (unModuleKey (moduleContextModule ctx)) (headerNameOf parsed)) exported),
              findingScope = ScopeKeyOfFile (moduleContextRef ctx),
              findingSpan = sp,
              findingMessage = message
            }
        ]

specExport :: Text
specExport = "spec"

-- | A module that exports @spec@ defines one, so only the export list is left
-- to change; any other may define none, and then it is not a spec at all.
fixFor :: Text -> [Text] -> [String]
fixFor moduleName exported =
  let name = T.unpack moduleName
      quoted :: String -> String
      quoted s = concat ["`", s, "`"]
      header :: String
      header = quoted (unwords ["module", name, "(spec)", "where"])
      destination :: String
      destination = "to a `.Gen` module if it is a generator, and otherwise to a module whose name does not end in `Spec`."
   in if specExport `elem` exported
        then
          [ concat ["Write ", header, "."],
            unwords ["Move whatever other modules import of", intercalate ", " [quoted (T.unpack e) | e <- exported, e /= specExport], destination]
          ]
        else
          [ unwords ["If it defines no `spec`, rename it so that its name does not end in `Spec`; otherwise write", concat [header, "."]],
            unwords ["Move whatever other modules import from it", destination]
          ]

exportsInstead :: [Text] -> Text
exportsInstead = \case
  [] -> "Exports nothing."
  exported -> T.concat ["Exports ", T.intercalate ", " exported, "."]
