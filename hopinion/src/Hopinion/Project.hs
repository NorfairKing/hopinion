{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Discovery: which packages a repository has, what is in them, and which of
-- them pair up.
--
-- Packages are found by walking for @.cabal@ files rather than by reading
-- @stack.yaml@, because the cabal file is what the build reads and walking
-- needs no stack knowledge.
module Hopinion.Project
  ( SourceRoot (..),
    relPathIn,
    PackageModel (..),
    ComponentModel (..),
    ModuleModel (..),
    discoverPackages,
    readPackageModel,
    pairsOf,
  )
where

import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.List (intercalate, isPrefixOf, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Distribution.ModuleName as CabalModule
import Distribution.PackageDescription
  ( BuildInfo (..),
    Executable (..),
    PackageDescription (..),
    TestSuite (..),
  )
import qualified Distribution.PackageDescription as Cabal
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Types.Library (Library (..))
import Distribution.Utils.Path (getSymbolicPath)
import Hopinion.Facts
import qualified Language.Haskell.Extension as CabalExt
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (joinPath, makeRelative, takeDirectory, takeExtension, (</>))

-- | Where the sources are, and what every reported path is relative to. The
-- two differ under Nix, where a package derivation is given only its own
-- subtree and its paths still have to read as repository-relative.
data SourceRoot = SourceRoot
  { sourceRootDir :: !FilePath,
    sourceRootPrefix :: !FilePath
  }
  deriving (Show, Eq)

relPathIn :: SourceRoot -> FilePath -> RelPath
relPathIn root f =
  RelPath
    ( T.pack
        ( case sourceRootPrefix root of
            "" -> makeRelative (sourceRootDir root) f
            p -> p </> makeRelative (sourceRootDir root) f
        )
    )

data ModuleModel = ModuleModel
  { moduleModelKey :: !ModuleKey,
    -- | Absolute, for reading.
    moduleModelFile :: !FilePath,
    -- | Repo-relative, for every fact and finding.
    moduleModelRelPath :: !RelPath
  }
  deriving (Show, Eq)

data ComponentModel = ComponentModel
  { componentModelKind :: !ComponentKind,
    componentModelDefaultExtensions :: ![Text],
    componentModelModules :: ![ModuleModel]
  }
  deriving (Show, Eq)

data PackageModel = PackageModel
  { packageModelName :: !PackageName,
    packageModelRole :: !PackageRole,
    packageModelDir :: !FilePath,
    packageModelRelDir :: !RelPath,
    packageModelComponents :: ![ComponentModel]
  }
  deriving (Show, Eq)

-- | Every directory holding a @.cabal@ file, in name order so that a run is
-- reproducible.
discoverPackages :: SourceRoot -> FilePath -> IO (Either Text [PackageModel])
discoverPackages root from = do
  dirs <- packageDirs from
  models <- forM (sort dirs) $ \dir -> do
    entries <- listDirectory dir
    case sort [dir </> e | e <- entries, takeExtension e == ".cabal"] of
      (cabalFile : _) -> Just <$> readPackageModel root cabalFile
      [] -> pure Nothing
  pure (sequence (catMaybes models))

packageDirs :: FilePath -> IO [FilePath]
packageDirs = go
  where
    -- Descending stops at a package: cabal packages do not nest, so anything
    -- below one is that package's own material. Without this, a package whose
    -- test fixtures are themselves little repositories would have them
    -- discovered as packages of the repository under analysis.
    go dir = do
      entries <- listDirectory dir
      if any ((== ".cabal") . takeExtension) entries
        then pure [dir]
        else do
          subs <- filterM (isSubdirectory dir) entries
          concat <$> mapM (go . (dir </>)) (sort subs)

    -- doesDirectoryExist rather than the negation of doesFileExist, so a broken
    -- symlink is skipped instead of being descended into.
    isSubdirectory dir e =
      if uninteresting e
        then pure False
        else doesDirectoryExist (dir </> e)

    -- Generated trees and build output must stay out of discovery. Hidden
    -- directories are skipped wholesale: .git, .stack-work and .direnv all hold
    -- copies of sources that are not this repository's.
    uninteresting e =
      "." `isPrefixOf` e
        || e `elem` ["dist-newstyle", "node_modules"]
        || "result" `isPrefixOf` e

readPackageModel :: SourceRoot -> FilePath -> IO (Either Text PackageModel)
readPackageModel root cabalFile = do
  contents <- BS.readFile cabalFile
  case snd (runParseResult (parseGenericPackageDescription contents)) of
    Left (_, errs) ->
      pure (Left (T.pack (unwords ["Failed to parse", cabalFile, ":", show errs])))
    Right gpd -> do
      let pd = flattenPackageDescription gpd
      let dir = takeDirectory cabalFile
      let name = T.pack (Cabal.unPackageName (Cabal.pkgName (package pd)))
      components <- traverse (componentOf root dir) (componentsOf pd)
      pure
        ( Right
            PackageModel
              { packageModelName = PackageName name,
                packageModelRole = if T.isSuffixOf "-gen" name then RoleGen else RoleMain,
                packageModelDir = dir,
                packageModelRelDir = relPathIn root dir,
                packageModelComponents = components
              }
        )

-- | The declared module list of every component, before any of it is resolved
-- to files on disk. @main-is@ is a file path rather than a module name in the
-- cabal file, and the module it names is always @Main@.
componentsOf :: PackageDescription -> [(ComponentKind, BuildInfo, [CabalModule.ModuleName])]
componentsOf pd =
  concat
    [ [(ComponentLib, libBuildInfo l, exposedModules l ++ otherModules (libBuildInfo l)) | Just l <- [library pd]],
      [(ComponentLib, libBuildInfo l, exposedModules l ++ otherModules (libBuildInfo l)) | l <- subLibraries pd],
      [(ComponentApp, buildInfo e, mainModule : otherModules (buildInfo e)) | e <- executables pd],
      [(ComponentTest, testBuildInfo t, mainModule : otherModules (testBuildInfo t)) | t <- testSuites pd],
      [ (ComponentBench, Cabal.benchmarkBuildInfo b, mainModule : otherModules (Cabal.benchmarkBuildInfo b))
        | b <- benchmarks pd
      ]
    ]
  where
    mainModule = CabalModule.fromString "Main"

componentOf :: SourceRoot -> FilePath -> (ComponentKind, BuildInfo, [CabalModule.ModuleName]) -> IO ComponentModel
componentOf root dir (kind, bi, modules) = do
  let sourceDirs = map (\d -> dir </> getSymbolicPath d) (hsSourceDirs bi)
  found <- traverse (resolveModule root sourceDirs) (filter (not . isAutogen) modules)
  pure
    ComponentModel
      { componentModelKind = kind,
        componentModelDefaultExtensions = map extensionText (defaultExtensions bi),
        componentModelModules = catMaybes found
      }

-- | @Paths_foo@ and friends are generated at build time, so they are declared
-- in the cabal file and absent from the source tree.
isAutogen :: CabalModule.ModuleName -> Bool
isAutogen m = "Paths_" `isPrefixOf` intercalate "." (CabalModule.components m)

resolveModule :: SourceRoot -> [FilePath] -> CabalModule.ModuleName -> IO (Maybe ModuleModel)
resolveModule root sourceDirs m = do
  let relative = joinPath (CabalModule.components m)
  let candidates = [d </> relative ++ ext | d <- sourceDirs, ext <- [".hs", ".lhs"]]
  existing <- filterM doesFileExist candidates
  pure $ case existing of
    (f : _) ->
      Just
        ModuleModel
          { moduleModelKey = ModuleKey (T.pack (intercalate "." (CabalModule.components m))),
            moduleModelFile = f,
            moduleModelRelPath = relPathIn root f
          }
    [] -> Nothing

extensionText :: CabalExt.Extension -> Text
extensionText = \case
  CabalExt.EnableExtension k -> T.pack (show k)
  CabalExt.DisableExtension k -> T.pack (concat ["No", show k])
  CabalExt.UnknownExtension s -> T.pack s

-- | Which packages are tested by which. A package with no gen package is a
-- case the result represents rather than drops.
pairsOf :: [PackageModel] -> [PackagePair]
pairsOf models =
  [ PackagePair
      { packagePairMain = packageModelName p,
        packagePairGen =
          let g = PackageName (T.pack (concat [T.unpack (packageNameText (packageModelName p)), "-gen"]))
           in if M.member g byName then GenPackage g else NoGenPackage
      }
    | p <- models,
      packageModelRole p == RoleMain
  ]
  where
    byName = M.fromList [(packageModelName p, p) | p <- models]
