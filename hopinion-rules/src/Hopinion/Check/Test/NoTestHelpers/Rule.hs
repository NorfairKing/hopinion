{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Test.NoTestHelpers.Rule (rule) where

import qualified Data.Text as T
import Hopinion.Facts.Decl
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "TestNoTestHelpers",
      ruleText = "A test file binds only spec at the top level.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckFromSource check)
    }

-- | Every top-level binding a test file has beside spec.
--
-- A type signature is not one of these. It cannot move on its own, and the
-- binding it belongs to is reported already, so counting it would ask for two
-- suppressions where there is one thing to move. Nor is a type, a class or an
-- instance: this is about the helpers, and a test file that defines a type has
-- a different conversation to have.
check :: ModuleContext -> ParsedModule -> CheckResult
check ctx _
  | not (moduleContextIsSpecFile ctx) = noResult
  | otherwise =
      findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingFix = Nothing,
              findingScope = ScopeKeyOfDecl (moduleContextRef ctx) (declFactName d),
              findingSpan = declFactSpan d,
              findingMessage =
                T.concat
                  [ "A top-level binding beside spec: ",
                    unDeclName (declFactName d),
                    "."
                  ]
            }
        | d <- moduleContextDecls ctx,
          declFactKind d == DeclKindValue,
          declFactName d /= specName
        ]

specName :: DeclName
specName = DeclName "spec"
