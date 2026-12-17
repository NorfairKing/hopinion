{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.ShowTypeApplication.Rule
  ( rule,
    withShowFunctions,
    defaultFunctions,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Hs.ShowTypeApplication.Extract
import Hopinion.Check.Hs.ShowTypeApplication.Fact
import Hopinion.Facts.Component (ComponentKind (..))
import Hopinion.Facts.Module
import Hopinion.Facts.Package (PackageRole (..))
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule = ruleOver defaultFunctions

-- | These rules with this rule over the given functions in place of 'rule',
-- which is how a repository chooses its own, or with it added to the end when
-- they do not have it.
--
-- The functions replace the defaults rather than adding to them, so a
-- repository that wants both writes @defaultFunctions <> ("tshow" :| [])@.
-- In place rather than beside, because two rules by one id are not a rule set.
-- The id is the same whatever the functions, so the repository's suppressions
-- keep their meaning.
--
-- A use is matched on its name without a qualifier, so a function given with
-- one, such as @Data.Text.show@, is read as its name alone.
withShowFunctions :: NonEmpty Text -> [Rule] -> [Rule]
withShowFunctions functions rules =
  let isThisRule :: Rule -> Bool
      isThisRule r = ruleId r == showTypeApplicationId
   in if any isThisRule rules
        then map (\r -> if isThisRule r then ruleOver functions else r) rules
        else rules ++ [ruleOver functions]

ruleOver :: NonEmpty Text -> Rule
ruleOver functions =
  Rule
    { ruleId = showTypeApplicationId,
      ruleText = "A function that renders any type names the type it renders.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckOverNodes (check (fmap unqualified functions)))
    }

-- | A name without the module it is qualified with, which is what a use is
-- matched on.
--
-- A function that renders is named with letters rather than symbols, so the
-- last dot in its name is where the qualifier ends.
unqualified :: Text -> Text
unqualified name = case T.breakOnEnd "." name of
  (_, "") -> name
  (_, occurrence) -> occurrence

-- | What a project gets without choosing: the functions in base that render a
-- value through its Show instance, and the pretty-printer the standards this
-- rule comes from name beside them.
defaultFunctions :: NonEmpty Text
defaultFunctions = "show" :| ["shows", "print", "traceShow", "ppShow"]

showTypeApplicationId :: RuleId
showTypeApplicationId = RuleId "HsShowTypeApplication"

-- | Whether what a module renders is output somebody depends on, or what a
-- failing test shows its reader.
data Code
  = CodeLibrary
  | CodeTest

check :: NonEmpty Text -> ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> CheckResult
check functions ctx _ exprs =
  findingsResult $ case codeOf ctx of
    CodeTest -> []
    CodeLibrary ->
      [ Finding
          { findingRule = showTypeApplicationId,
            findingFix = Nothing,
            findingScope = untypedShowScope us,
            findingSpan = untypedShowSpan us,
            findingMessage =
              T.pack
                ( unwords
                    [ "A use of",
                      T.unpack (untypedShowFunction us),
                      "without a type application."
                    ]
                )
          }
      | us <- untypedShowsOf functions ctx exprs
      ]

-- | A gen package holds what test suites share, so it is test code as much as
-- a test suite is.
--
-- [check:tag TestCode] What counts as test code is decided the same way by
-- every rule that exempts it, so a change to it here belongs there too.
-- The rules keep their own copies because each says in its own terms why test
-- code is exempt from it.
codeOf :: ModuleContext -> Code
codeOf ctx = case moduleContextPackageRole ctx of
  PackageRoleGen -> CodeTest
  PackageRoleMain -> case moduleContextComponent ctx of
    ComponentKindTest -> CodeTest
    ComponentKindLib -> CodeLibrary
    ComponentKindApp -> CodeLibrary
    ComponentKindBench -> CodeLibrary
