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
                 findingFix = fixLines (importFix hierarchy (importSiteModule imp)),
                 findingScope = scopeOf ctx (importSiteSpan imp),
                 findingSpan = importSiteModuleSpan imp,
                 findingMessage = T.pack (unwords ["An import of", T.unpack (unModuleKey (importSiteModule imp)), "to work on paths as strings."])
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
  [ "Replace this `FilePath` with `Path b t` from the path package: `Path Abs File`, `Path Rel File`, `Path Abs Dir`, `Path Rel Dir`, or polymorphic in `b` or `t`.",
    parseOnce,
    "Write literals as `[absfile|...|]`, `[relfile|...|]`, `[absdir|...|]` or `[reldir|...|]`.",
    "Where a library only takes a `FilePath`, convert at the call with `fromAbsFile`, `fromRelFile`, `fromAbsDir` or `fromRelDir`, and with `toFilePath` only for a polymorphic path.",
    "Add path to the component's dependencies, in package.yaml if the package uses hpack."
  ]

parseOnce :: String
parseOnce = "Parse a string into a path once, where it enters the program, with `parseAbsFile` and its siblings, or with `resolveFile'` and `resolveDir'` from path-io."

importFix :: StringPathHierarchy -> ModuleKey -> [String]
importFix hierarchy imported =
  let removeThis :: String
      removeThis = unwords ["Remove this import of", concat ["`", T.unpack (unModuleKey imported), "`"]]
   in case hierarchy of
        StringPathHierarchyFilePath ->
          [ unwords [removeThis, "and use path's `</>`, `parent`, `filename`, `dirname`, `fileExtension`, `addExtension` and `replaceExtension` from `Path` instead, on `Path b t` values rather than strings."],
            parseOnce,
            "Add path to the component's dependencies, in package.yaml if the package uses hpack, and remove filepath from them once nothing else uses it."
          ]
        StringPathHierarchyDirectory ->
          [ unwords [removeThis, "and use the functions of the same purpose from `Path.IO` in path-io instead, on `Path b t` values rather than strings."],
            "Use `doesFileExist` and `doesDirExist` for `doesFileExist` and `doesDirectoryExist`.",
            "Use `ensureDir` for `createDirectoryIfMissing True`, and `createDir` for `createDirectory`.",
            "Use `listDir`, which returns the directories and the files apart and as absolute paths, for `listDirectory` and `getDirectoryContents`.",
            "Use `getCurrentDir`, `getHomeDir` and `getTempDir` for `getCurrentDirectory`, `getHomeDirectory` and `getTemporaryDirectory`.",
            "Use `removeFile`, `removeDir` and `removeDirRecur` for `removeFile`, `removeDirectory` and `removeDirectoryRecursive`.",
            "Use `copyFile`, `renameFile` and `renameDir` for `copyFile`, `renameFile` and `renameDirectory`.",
            "Use `makeAbsolute`, `resolveFile'` or `resolveDir'` for `makeAbsolute`.",
            parseOnce,
            "Add path and path-io to the component's dependencies, in package.yaml if the package uses hpack, and remove directory from them once nothing else uses it."
          ]
