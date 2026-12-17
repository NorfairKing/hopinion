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

-- | A newtype's field is told the one name it may have, and the other two are
-- offered one, because what follows the prefix is theirs to choose.
fixFor :: UnprefixedName -> [String]
fixFor un =
  let th = unprefixedNameType un
      role = unprefixedNameRole un
      typeName = T.unpack (unTypeHead th)
      rename :: String -> [String] -> String
      rename what alternative =
        unwords
          ( [ "Rename the",
              what,
              concat ["`", T.unpack (unprefixedNameWritten un), "`"],
              "of",
              concat ["`", typeName, "`"],
              "to",
              concat ["`", T.unpack (suggestedName role th (unprefixedNameWritten un)), "`,"]
            ]
              ++ alternative
              ++ ["at its declaration and at every use."]
          )
      orStartingWith :: String -> [String]
      orStartingWith prefix = ["or to another name that starts with", concat ["`", prefix, "`,"]]
   in case role of
        NameRoleConstructor -> [rename "constructor" (orStartingWith typeName)]
        NameRoleField -> [rename "field" (orStartingWith (fieldPrefix typeName))]
        NameRoleNewtypeField -> [rename "field" []]

-- | A newtype's field is told what to be called, because there is exactly one
-- name it may have. The other two are told what they are, because what is
-- wrong with them is the prefix and what follows it is theirs to choose.
messageFor :: NameRole -> Text -> TypeHead -> Text
messageFor role written th = case role of
  NameRoleConstructor ->
    T.concat ["A constructor of ", unTypeHead th, " called ", written, "."]
  NameRoleField ->
    T.concat ["A field of ", unTypeHead th, " called ", written, "."]
  NameRoleNewtypeField ->
    T.concat
      [ "The field of the newtype ",
        unTypeHead th,
        " called ",
        written,
        " rather than ",
        newtypeFieldName th,
        "."
      ]
