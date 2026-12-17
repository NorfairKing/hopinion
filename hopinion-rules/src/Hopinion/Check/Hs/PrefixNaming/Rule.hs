{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.PrefixNaming.Rule (rule) where

import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, TyClDecl)
import Hopinion.Check.Hs.PrefixNaming.Extract
import Hopinion.Check.Hs.PrefixNaming.Fact
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsPrefixNaming",
      ruleText = "Name a constructor or field after its type, and a newtype's field unExample.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes check)
    }

check :: ModuleContext -> ParsedModule -> [TyClDecl GhcPs] -> CheckResult
check mf _ tyClDecls =
  findingsResult
    [ Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (fixFor un),
          findingScope = unprefixedNameScope un,
          findingSpan = unprefixedNameSpan un,
          findingMessage =
            messageFor
              (unprefixedNameRole un)
              (unprefixedNameWritten un)
              (unprefixedNameType un)
        }
    | un <- unprefixedNamesOf mf tyClDecls
    ]

fixFor :: UnprefixedName -> [String]
fixFor un =
  [ concat
      [ "Rename to `",
        T.unpack (suggestedName (unprefixedNameRole un) (unprefixedNameType un) (unprefixedNameWritten un)),
        "`."
      ]
  ]

messageFor :: NameRole -> Text -> TypeHead -> Text
messageFor role written th =
  let what :: Text
      what = case role of
        NameRoleConstructor -> "constructor"
        NameRoleField -> "field"
        NameRoleNewtypeField -> "field"
   in T.concat ["A ", what, " of ", unTypeHead th, " called ", written, "."]
