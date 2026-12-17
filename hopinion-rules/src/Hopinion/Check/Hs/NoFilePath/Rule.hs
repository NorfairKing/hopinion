{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.Check.Hs.NoFilePath.Rule (rule) where

import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Check.Hs.NoFilePath.Extract (namesOf)
import Hopinion.Check.Hs.NoFilePath.Fact
import Hopinion.Facts.Decl (ImportSite (..))
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoFilePath",
      ruleText = "A path is a Path, not a FilePath.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl = RuleImplModule (ModuleCheckFromSource check)
    }

check :: ModuleContext -> ParsedModule -> CheckResult
check ctx parsed =
  findingsResult
    ( [ Finding
          { findingRule = ruleId rule,
            findingFix = Nothing,
            findingScope = nameFactScope nf,
            findingSpan = nameFactSpan nf,
            findingMessage = "The type FilePath."
          }
      | nf <- namesOf ctx parsed,
        nameFactText nf == "FilePath"
      ]
        ++ [ Finding
               { findingRule = ruleId rule,
                 findingFix = Nothing,
                 findingScope = scopeOf ctx (importSiteSpan imp),
                 findingSpan = importSiteModuleSpan imp,
                 findingMessage = T.pack (unwords ["An import of", T.unpack (unModuleKey (importSiteModule imp)), "to work on paths as strings."])
               }
           | imp <- moduleContextImports ctx,
             any (`moduleIsWithin` importSiteModule imp) stringPathModules
           ]
    )

-- | The roots of the module hierarchies that work on paths as strings.
stringPathModules :: [Text]
stringPathModules =
  [ "System.FilePath",
    "System.Directory"
  ]
