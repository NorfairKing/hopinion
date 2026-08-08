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
    sourceFileIn,
    PackageModel (..),
    ComponentModel (..),
    ModuleModel (..),
    ModuleSource (..),
    discoverPackages,
    readPackageModel,
    unclaimedSourceFiles,
  )
where

import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import Data.List (intercalate, isPrefixOf, nub, sort, stripPrefix)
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
import System.FilePath (joinPath, makeRelative, splitDirectories, takeDirectory, takeExtension, (</>))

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

-- | The inverse of 'relPathIn': where to read the file a reported path names.
--
-- 'Nothing' when the path is outside this root, which is the ordinary case for
-- a run given one root per package: each path belongs to exactly one of them.
sourceFileIn :: SourceRoot -> RelPath -> Maybe FilePath
sourceFileIn root rp =
  let parts = splitDirectories (T.unpack (relPathText rp))
   in case splitDirectories (sourceRootPrefix root) of
        [] -> Just (sourceRootDir root </> joinPath parts)
        prefix -> case stripPrefix prefix parts of
          Nothing -> Nothing
          Just rest -> Just (sourceRootDir root </> joinPath rest)

data ModuleModel = ModuleModel
  { moduleModelKey :: !ModuleKey,
    -- | Absolute, for reading.
    moduleModelFile :: !FilePath,
    -- | Repo-relative, for every fact and finding.
    moduleModelRelPath :: !RelPath,
    moduleModelSource :: !ModuleSource
  }
  deriving (Show, Eq)

-- | Whether the file behind a declared module is Haskell to read or a
-- preprocessor input to abstain on.
data ModuleSource
  = HaskellSource
  | PreprocessedSource
  deriving (Show, Eq)

data ComponentModel = ComponentModel
  { componentModelKind :: !ComponentKind,
    componentModelDefaultExtensions :: ![Text],
    componentModelModules :: ![ModuleModel],
    -- | What the cabal file says the component contains, which is what the
    -- project layer asserts the facts cover. Taken from the cabal file rather
    -- than from what resolved, or the assertion would compare a list against
    -- itself and a module that vanished from disk would go unnoticed.
    componentModelDeclaredModules :: ![ModuleKey],
    componentModelSourceDirs :: ![FilePath]
  }
  deriving (Show, Eq)

data PackageModel = PackageModel
  { packageModelName :: !PackageName,
    packageModelRole :: !PackageRole,
    packageModelDir :: !FilePath,
    packageModelRelDir :: !RelPath,
    packageModelComponents :: ![ComponentModel],
    -- | What the cabal file declares as extra source files. That is data
    -- rather than modules, so a Haskell file there is not a module that fell
    -- out of a component.
    packageModelDataPaths :: ![FilePath]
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
    -- test resources are themselves little repositories would have them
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
                packageModelComponents = components,
                packageModelDataPaths = map (dir </>) (dataPathsOf pd)
              }
        )

-- | What every component declares, before any of it is resolved to files on
-- disk. @main-is@ is a file path rather than a module name, so it is carried
-- separately: the module inside it is @Main@ whatever the file is called, and
-- looking for @Main.hs@ instead would miss a suite whose main is @Spec.hs@.
componentsOf :: PackageDescription -> [DeclaredComponent]
componentsOf pd =
  concat
    [ [DeclaredComponent ComponentLib (libBuildInfo l) (libraryModules l) Nothing | Just l <- [library pd]],
      [DeclaredComponent ComponentLib (libBuildInfo l) (libraryModules l) Nothing | l <- subLibraries pd],
      [ DeclaredComponent ComponentApp (buildInfo e) (otherModules (buildInfo e)) (Just (modulePath e))
      | e <- executables pd
      ],
      [ DeclaredComponent ComponentTest (testBuildInfo t) (otherModules (testBuildInfo t)) (mainOfTest t)
      | t <- testSuites pd
      ],
      [ DeclaredComponent
          ComponentBench
          (Cabal.benchmarkBuildInfo b)
          (otherModules (Cabal.benchmarkBuildInfo b))
          (mainOfBenchmark b)
      | b <- benchmarks pd
      ]
    ]
  where
    libraryModules l = exposedModules l ++ otherModules (libBuildInfo l)

    mainOfTest t = case testInterface t of
      Cabal.TestSuiteExeV10 _ p -> Just p
      _ -> Nothing

    mainOfBenchmark b = case Cabal.benchmarkInterface b of
      Cabal.BenchmarkExeV10 _ p -> Just p
      _ -> Nothing

data DeclaredComponent = DeclaredComponent
  { declaredKind :: !ComponentKind,
    declaredBuildInfo :: !BuildInfo,
    declaredModules :: ![CabalModule.ModuleName],
    declaredMainIs :: !(Maybe FilePath)
  }

componentOf :: SourceRoot -> FilePath -> DeclaredComponent -> IO ComponentModel
componentOf root dir declared = do
  let bi = declaredBuildInfo declared
  let kind = declaredKind declared
  let sourceDirs = map (\d -> dir </> getSymbolicPath d) (hsSourceDirs bi)
  let wanted = filter (not . isAutogen) (declaredModules declared)
  found <- traverse (resolveModule root sourceDirs) wanted
  mainModule <- traverse (resolveMain root sourceDirs) (declaredMainIs declared)
  pure
    ComponentModel
      { componentModelKind = kind,
        componentModelDefaultExtensions = map extensionText (defaultExtensions bi),
        componentModelModules = catMaybes found ++ catMaybes (catMaybes [mainModule]),
        componentModelDeclaredModules =
          map moduleKeyOf wanted
            ++ [ModuleKey "Main" | Just _ <- [declaredMainIs declared]],
        componentModelSourceDirs = sourceDirs
      }

-- | @Paths_foo@ and friends are generated at build time, so they are declared
-- in the cabal file and absent from the source tree.
isAutogen :: CabalModule.ModuleName -> Bool
isAutogen m = "Paths_" `isPrefixOf` intercalate "." (CabalModule.components m)

resolveModule :: SourceRoot -> [FilePath] -> CabalModule.ModuleName -> IO (Maybe ModuleModel)
resolveModule root sourceDirs m = do
  let relative = joinPath (CabalModule.components m)
  let candidatesWith exts = [d </> relative ++ ext | d <- sourceDirs, ext <- exts]
  haskell <- filterM doesFileExist (candidatesWith haskellExtensions)
  preprocessed <- filterM doesFileExist (candidatesWith preprocessorExtensions)
  -- Haskell first: a package may ship both, in which case the checked-in
  -- module is the one to read.
  pure $ case (haskell, preprocessed) of
    (f : _, _) -> Just (modelFor HaskellSource f)
    ([], f : _) -> Just (modelFor PreprocessedSource f)
    ([], []) -> Nothing
  where
    modelFor source f =
      ModuleModel
        { moduleModelKey = ModuleKey (T.pack (intercalate "." (CabalModule.components m))),
          moduleModelFile = f,
          moduleModelRelPath = relPathIn root f,
          moduleModelSource = source
        }

haskellExtensions :: [String]
haskellExtensions = [".hs", ".lhs"]

-- | alex, happy and hsc2hs inputs. The module they declare is real and its
-- source is generated at build time, so it is neither a Haskell module to read
-- nor a module that vanished from the tree.
preprocessorExtensions :: [String]
preprocessorExtensions = [".x", ".y", ".hsc", ".chs"]

extensionText :: CabalExt.Extension -> Text
extensionText = \case
  CabalExt.EnableExtension k -> T.pack (show k)
  CabalExt.DisableExtension k -> T.pack ("No" ++ show k)
  CabalExt.UnknownExtension s -> T.pack s

-- | Haskell files under a package's source directories that no component
-- claims.
--
-- These are invisible to every layer, so a suppression written in one is
-- watched by nobody: it can neither be used nor reported unused, which is
-- exactly the silent accumulation the annotation mechanism exists to prevent.
-- Dropping a module from a cabal file and leaving the file behind is all it
-- takes.
unclaimedSourceFiles :: PackageModel -> IO [FilePath]
unclaimedSourceFiles pm = do
  let claimed = [moduleModelFile m | c <- packageModelComponents pm, m <- componentModelModules c]
  let dirs = concatMap componentModelSourceDirs (packageModelComponents pm)
  present <- concat <$> traverse (haskellFilesUnder (packageModelDataPaths pm)) (nub dirs)
  pure (sort (filter (`notElem` claimed) (nub present)))

-- | Whether a path is, or is under, something the cabal file declares as data.
isDataPath :: [FilePath] -> FilePath -> Bool
isDataPath dataPaths path = any covers dataPaths
  where
    covers d = path == d || (d ++ "/") `isPrefixOf` path

-- Two kinds of directory are somebody else's: one holding a cabal file is its
-- own package, and one the cabal file declares as data holds data.
haskellFilesUnder :: [FilePath] -> FilePath -> IO [FilePath]
haskellFilesUnder dataPaths dir = do
  isDir <- doesDirectoryExist dir
  if not isDir || isDataPath dataPaths dir
    then pure []
    else do
      entries <- listDirectory dir
      if any ((== ".cabal") . takeExtension) entries
        then pure []
        else
          concat
            <$> traverse
              ( \e -> do
                  let path = dir </> e
                  sub <- doesDirectoryExist path
                  if sub
                    then haskellFilesUnder dataPaths path
                    else pure [path | takeExtension path `elem` [".hs", ".lhs"], not (isDataPath dataPaths path)]
              )
              entries

-- | Each @extra-source-files@ entry, up to its first glob. hpack expands a
-- glob into the file list, so an entry is usually a whole file path and
-- occasionally a directory prefix. Either way, a package that declares
-- something as extra source files has said it is data rather than a module.
dataPathsOf :: PackageDescription -> [FilePath]
dataPathsOf pd =
  [ joinPath literal
  | entry <- extraSrcFiles pd,
    let literal = takeWhile (not . isGlob) (splitDirectories entry),
    not (null literal)
  ]
  where
    isGlob = any (`elem` ("*?[" :: String))

moduleKeyOf :: CabalModule.ModuleName -> ModuleKey
moduleKeyOf m = ModuleKey (T.pack (intercalate "." (CabalModule.components m)))

-- | The module a component's @main-is@ names, which is always @Main@ however
-- the file is spelled.
resolveMain :: SourceRoot -> [FilePath] -> FilePath -> IO (Maybe ModuleModel)
resolveMain root sourceDirs mainIs = do
  let candidates = [d </> mainIs | d <- sourceDirs]
  existing <- filterM doesFileExist candidates
  pure $ case existing of
    (f : _) ->
      Just
        ModuleModel
          { moduleModelKey = ModuleKey "Main",
            moduleModelFile = f,
            moduleModelRelPath = relPathIn root f,
            moduleModelSource =
              if takeExtension f `elem` preprocessorExtensions
                then PreprocessedSource
                else HaskellSource
          }
    [] -> Nothing
