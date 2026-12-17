{-# LANGUAGE LambdaCase #-}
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
            findingFix = fixLines typeFix,
            findingScope = nameFactScope nf,
            findingSpan = nameFactSpan nf,
            findingMessage = "The type FilePath."
          }
      | nf <- namesOf ctx parsed,
        nameFactText nf == "FilePath"
      ]
        ++ [ Finding
               { findingRule = ruleId rule,
                 findingFix = fixLines [importFix hierarchy],
                 findingScope = scopeOf ctx (importSiteSpan imp),
                 findingSpan = importSiteModuleSpan imp,
                 findingMessage = T.concat ["An import of ", unModuleKey (importSiteModule imp), "."]
               }
           | imp <- moduleContextImports ctx,
             hierarchy <- take 1 [h | h <- stringPathHierarchies, stringPathRoot h `moduleIsWithin` importSiteModule imp]
           ]
    )

-- | The module hierarchies that work on paths as strings, told apart because
-- each is replaced by a different library.
data StringPathHierarchy
  = StringPathHierarchyFilePath
  | StringPathHierarchyDirectory

stringPathHierarchies :: [StringPathHierarchy]
stringPathHierarchies = [StringPathHierarchyFilePath, StringPathHierarchyDirectory]

stringPathRoot :: StringPathHierarchy -> Text
stringPathRoot = \case
  StringPathHierarchyFilePath -> "System.FilePath"
  StringPathHierarchyDirectory -> "System.Directory"

typeFix :: [String]
typeFix =
  [ "Use `Path Abs File`, `Path Rel Dir` and so on from path, parsed once where the string enters the program.",
    "Convert with `fromAbsFile` and its siblings only where a library needs a `FilePath`."
  ]

importFix :: StringPathHierarchy -> String
importFix = \case
  StringPathHierarchyFilePath -> "Use `</>`, `parent`, `filename` and `fileExtension` from `Path` instead."
  StringPathHierarchyDirectory -> "Use the same functions from `Path.IO` in path-io instead, such as `ensureDir` for `createDirectoryIfMissing True` and `listDir` for `listDirectory`."
