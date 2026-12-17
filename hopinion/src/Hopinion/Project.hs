{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Discovery: what is in a package, and how to read one of its files.
--
-- A package is read through its @.cabal@ file rather than through
-- @stack.yaml@, because the cabal file is what the build reads.
module Hopinion.Project
  ( SourceRoot (..),
    relPathIn,
    sourceFileIn,
    PackageModel (..),
    ComponentModel (..),
    ModuleModel (..),
    ModuleSource (..),
    EntryPoint (..),
    entryPointOf,
    DiscoveryError (..),
    renderDiscoveryError,
    readPackageIn,
    unclaimedSourceFiles,
    readSource,
  )
where

import Control.Monad (filterM)
import qualified Data.ByteString as BS
import Data.Char (isLower, isUpper)
import Data.List (intercalate, isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Distribution.CabalSpecVersion (CabalSpecVersion)
import Distribution.Compiler (CompilerFlavor (GHC))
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
import Distribution.Parsec.Error (PError)
import Distribution.Simple.Glob (GlobResult (..), fileGlobMatches, parseFileGlob)
import Distribution.Simple.Glob.Internal (Glob)
import Distribution.Types.Library (Library (..))
import Distribution.Types.LibraryName (LibraryName (..))
import Distribution.Types.UnqualComponentName (unUnqualComponentName)
import Distribution.Utils.Path (getSymbolicPath)
import Hopinion.Facts.Component
import Hopinion.Facts.Module (ModuleRole (..))
import Hopinion.Facts.Name
import Hopinion.Facts.Package
import qualified Language.Haskell.Extension as CabalExt
import Path
  ( Abs,
    Dir,
    File,
    Path,
    Rel,
    addExtension,
    fileExtension,
    parent,
    parseRelDir,
    parseRelFile,
    stripProperPrefix,
    toFilePath,
    (</>),
  )
import Path.IO (forgivingAbsence, getModificationTime, listDir)

-- | Where the sources are, and what every reported path is relative to. The
-- two differ under Nix, where a package derivation is given only its own
-- subtree and its paths still have to read as repository-relative.
--
-- 'Nothing' for the prefix rather than an empty one, because a repository is
-- what reported paths are already relative to and joining in a @.@ would
-- produce paths like @hopinion/.@.
data SourceRoot = SourceRoot
  { sourceRootDir :: !(Path Abs Dir),
    sourceRootPrefix :: !(Maybe (Path Rel Dir))
  }

-- | What to call a file the tool read, in a report or a fact.
--
-- 'Nothing' when the file is not under this root at all, which is a caller
-- mistake rather than a fact about the code.
relPathIn :: SourceRoot -> Path Abs File -> Maybe (Path Rel File)
relPathIn root f = do
  inside <- stripProperPrefix (sourceRootDir root) f
  pure (maybe inside (</> inside) (sourceRootPrefix root))

-- | The inverse of 'relPathIn': where to read the file a reported path names.
--
-- 'Nothing' when the path is outside this root, which is the ordinary case for
-- a run given one root per package: each path belongs to exactly one of them.
sourceFileIn :: SourceRoot -> Path Rel File -> Maybe (Path Abs File)
sourceFileIn root rp =
  case sourceRootPrefix root of
    Nothing -> Just (sourceRootDir root </> rp)
    Just prefix -> (sourceRootDir root </>) <$> stripProperPrefix prefix rp

data ModuleModel = ModuleModel
  { moduleModelKey :: !ModuleKey,
    -- | Absolute, for reading.
    moduleModelFile :: !(Path Abs File),
    -- | Repo-relative, for every fact and finding.
    moduleModelRelPath :: !(Path Rel File),
    moduleModelSource :: !ModuleSource,
    moduleModelRole :: !ModuleRole
  }

-- | Whether the file behind a declared module is Haskell to read or a
-- preprocessor input, which holds no Haskell and so is read by nothing here.
data ModuleSource
  = ModuleSourceHaskell
  | ModuleSourcePreprocessed
  deriving (Eq)

data ComponentModel = ComponentModel
  { componentModelKind :: !ComponentKind,
    -- | What the cabal file calls this component, which tells two of them
    -- apart when their kinds and their module names are the same: a package
    -- with four test suites has four modules called @Main@.
    componentModelName :: !ComponentName,
    componentModelDefaultExtensions :: ![Text],
    componentModelModules :: ![ModuleModel],
    -- | What the cabal file says the component contains, which the project
    -- layer asserts the facts cover. From the cabal file rather than from what
    -- resolved, or the assertion would compare a list against itself and a
    -- module that vanished from disk would go unnoticed.
    componentModelDeclaredModules :: ![ModuleKey],
    componentModelSourceDirs :: ![Path Abs Dir]
  }

data PackageModel = PackageModel
  { packageModelName :: !PackageName,
    packageModelRole :: !PackageRole,
    packageModelDir :: !(Path Abs Dir),
    -- | The cabal file, which is a real file to point a reader at where the
    -- directory it sits in is not.
    packageModelCabal :: !(Path Rel File),
    packageModelComponents :: ![ComponentModel],
    packageModelExtraSourceFiles :: !ExtraSourceFiles
  }

-- | What can stop a package from being read at all, as what happened rather
-- than as the sentence about it.
--
-- Typed, so that a new way of failing is a constructor every site has to
-- reconsider rather than a string somebody has to go and find, and so that the
-- sentence a reader sees is written in one place. Cabal's own parse errors are
-- the exception: they are that library's rendering of its own syntax, passed
-- through rather than owned here.
data DiscoveryError
  = DiscoveryErrorNoDirectoryAt !(Path Abs Dir)
  | DiscoveryErrorNoCabalFileIn !(Path Abs Dir)
  | DiscoveryErrorCabalFileOutsideRoot !(Path Abs File)
  | DiscoveryErrorCabalFileUnparseable !(Path Abs File) !Text
  deriving (Show, Eq)

renderDiscoveryError :: DiscoveryError -> Text
renderDiscoveryError = \case
  DiscoveryErrorNoDirectoryAt dir ->
    T.pack (unwords ["There is no directory at", toFilePath dir, "to read a package from."])
  DiscoveryErrorNoCabalFileIn dir ->
    T.pack (unwords ["No cabal file in", toFilePath dir])
  DiscoveryErrorCabalFileOutsideRoot cabalFile ->
    T.pack (unwords ["Outside the source root:", toFilePath cabalFile])
  DiscoveryErrorCabalFileUnparseable cabalFile errs ->
    T.pack (unwords ["Failed to parse", toFilePath cabalFile, ":", T.unpack errs])

-- | The package in this directory, which is the one a check was handed.
--
-- A directory with more than one cabal file is read through the first in name
-- order, which is what cabal itself would refuse to do and nothing here has to
-- decide.
--
-- The listing itself says whether the directory is there, rather than a
-- question asked first: a producing command that dies has written no report,
-- and anything between the asking and the listing could delete the directory.
readPackageIn :: SourceRoot -> Path Abs Dir -> IO (Either DiscoveryError PackageModel)
readPackageIn root dir = do
  listed <- forgivingAbsence (listDir dir)
  case listed of
    Nothing -> pure (Left (DiscoveryErrorNoDirectoryAt dir))
    Just (_, files) -> case sort (filter ((== Just ".cabal") . fileExtension) files) of
      [] -> pure (Left (DiscoveryErrorNoCabalFileIn dir))
      (cabalFile : _) -> readPackageModel root cabalFile

readPackageModel :: SourceRoot -> Path Abs File -> IO (Either DiscoveryError PackageModel)
readPackageModel root cabalFile = do
  contents <- BS.readFile (toFilePath cabalFile)
  case (snd (runParseResult (parseGenericPackageDescription contents)), relPathIn root cabalFile) of
    (_, Nothing) ->
      pure (Left (DiscoveryErrorCabalFileOutsideRoot cabalFile))
    (Left (_, errs), _) ->
      pure (Left (DiscoveryErrorCabalFileUnparseable cabalFile (T.pack (show @(NonEmpty PError) errs))))
    (Right gpd, Just relCabal) -> do
      let pd = flattenPackageDescription gpd
      let dir = parent cabalFile
      let name = T.pack (Cabal.unPackageName (Cabal.pkgName (package pd)))
      components <- traverse (componentOf root dir) (componentsOf pd)
      pure
        ( Right
            PackageModel
              { packageModelName = PackageName name,
                packageModelRole = if T.isSuffixOf "-gen" name then PackageRoleGen else PackageRoleMain,
                packageModelDir = dir,
                packageModelCabal = relCabal,
                packageModelComponents = components,
                packageModelExtraSourceFiles = extraSourceFilesOf pd
              }
        )

-- | What every component declares, before any of it is resolved to files on
-- disk. @main-is@ is a file path rather than a module name, so it is carried
-- separately: the module inside it is the one @-main-is@ names, which is
-- @Main@ whatever the file is called when there is no such flag, and looking
-- for @Main.hs@ instead would miss a suite whose main is @Spec.hs@.
componentsOf :: PackageDescription -> [DeclaredComponent]
componentsOf pd =
  concat
    [ [ DeclaredComponent ComponentKindLib (nameOfLibrary l) (libBuildInfo l) (libraryModules l) Nothing
      | Just l <- [library pd]
      ],
      [ DeclaredComponent ComponentKindLib (nameOfLibrary l) (libBuildInfo l) (libraryModules l) Nothing
      | l <- subLibraries pd
      ],
      [ DeclaredComponent
          ComponentKindApp
          (unqualName (exeName e))
          (buildInfo e)
          (otherModules (buildInfo e))
          (parseRelFile (getSymbolicPath (modulePath e)))
      | e <- executables pd
      ],
      [ DeclaredComponent
          ComponentKindTest
          (unqualName (testName t))
          (testBuildInfo t)
          (otherModules (testBuildInfo t) ++ testModuleOf t)
          (mainOfTest t)
      | t <- testSuites pd
      ],
      [ DeclaredComponent
          ComponentKindBench
          (unqualName (Cabal.benchmarkName b))
          (Cabal.benchmarkBuildInfo b)
          (otherModules (Cabal.benchmarkBuildInfo b))
          (mainOfBenchmark b)
      | b <- benchmarks pd
      ]
    ]
  where
    libraryModules l = exposedModules l ++ otherModules (libBuildInfo l)

    -- The main library has no name of its own, and every other component does.
    nameOfLibrary l = case libName l of
      LMainLibName -> ComponentName "lib"
      LSubLibName n -> unqualName n

    unqualName = ComponentName . T.pack . unUnqualComponentName

    -- A cabal file says main-is as a string, so this is where one becomes a
    -- path. A name that is not a relative file is no module to look for.
    mainOfTest t = case testInterface t of
      Cabal.TestSuiteExeV10 _ p -> parseRelFile (getSymbolicPath p)
      _ -> Nothing

    -- A detailed suite names its entry point as a module rather than a file,
    -- and lists it nowhere else, so without this it would be no module of
    -- its suite at all.
    testModuleOf t = case testInterface t of
      Cabal.TestSuiteLibV09 _ m -> [m]
      _ -> []

    mainOfBenchmark b = case Cabal.benchmarkInterface b of
      Cabal.BenchmarkExeV10 _ p -> parseRelFile (getSymbolicPath p)
      _ -> Nothing

data DeclaredComponent = DeclaredComponent
  { declaredComponentKind :: !ComponentKind,
    declaredComponentName :: !ComponentName,
    declaredComponentBuildInfo :: !BuildInfo,
    declaredComponentModules :: ![CabalModule.ModuleName],
    declaredComponentMainIs :: !(Maybe (Path Rel File))
  }

componentOf :: SourceRoot -> Path Abs Dir -> DeclaredComponent -> IO ComponentModel
componentOf root dir declared = do
  let bi = declaredComponentBuildInfo declared
  let kind = declaredComponentKind declared
  let sourceDirs = [dir </> d | Just d <- map (parseRelDir . getSymbolicPath) (hsSourceDirs bi)]
  let wanted = filter (not . isAutogen) (declaredComponentModules declared)
  found <- traverse (resolveModule root sourceDirs) wanted
  let entry = entryPointOf (Cabal.hcOptions GHC bi)
  mainModule <- traverse (resolveMain root sourceDirs entry) (declaredComponentMainIs declared)
  pure
    ComponentModel
      { componentModelKind = kind,
        componentModelName = declaredComponentName declared,
        componentModelDefaultExtensions = map extensionText (defaultExtensions bi),
        componentModelModules = catMaybes found ++ catMaybes (catMaybes [mainModule]),
        componentModelDeclaredModules =
          map moduleKeyOf wanted
            ++ [entryPointModule entry | Just _ <- [declaredComponentMainIs declared]],
        componentModelSourceDirs = sourceDirs
      }

-- | Where a component's program starts.
--
-- GHC writes the entry module's @.hie@ file under that module's name, so the
-- name has to come from here for the module to be found covered.
-- The main file's header has to agree with it for the component to build at
-- all, so the flag says everything the file would.
data EntryPoint = EntryPoint
  { entryPointModule :: !ModuleKey,
    entryPointFunction :: !DeclName
  }
  deriving (Show, Eq)

-- | The entry point that a component's GHC options give, reading @-main-is@
-- the way GHC does: @Foo.Bar@ is a module, @Foo.Bar.baz@ is a function in one,
-- and @baz@ is a function in @Main@.
-- The last @-main-is@ wins, as a later flag does in GHC.
entryPointOf :: [String] -> EntryPoint
entryPointOf ghcOptions =
  let lastMainIs :: [String] -> Maybe String
      lastMainIs = \case
        "-main-is" : arg : rest -> Just (fromMaybe arg (lastMainIs rest))
        _ : rest -> lastMainIs rest
        [] -> Nothing
   in maybe
        EntryPoint
          { entryPointModule = ModuleKey "Main",
            entryPointFunction = DeclName "main"
          }
        readMainIs
        (lastMainIs ghcOptions)

-- | One @-main-is@ argument, split as GHC splits it: at its last dot when what
-- follows starts lowercase, and otherwise by whether it starts uppercase.
readMainIs :: String -> EntryPoint
readMainIs arg =
  let (reversedFunction, reversedModule) = break (== '.') (reverse arg)
   in case (reverse reversedFunction, reversedModule) of
        (function@(c : _), _ : reversedModuleName)
          | isLower c ->
              EntryPoint
                { entryPointModule = ModuleKey (T.pack (reverse reversedModuleName)),
                  entryPointFunction = DeclName (T.pack function)
                }
        _ -> case arg of
          c : _
            | isUpper c ->
                EntryPoint
                  { entryPointModule = ModuleKey (T.pack arg),
                    entryPointFunction = DeclName "main"
                  }
          _ ->
            EntryPoint
              { entryPointModule = ModuleKey "Main",
                entryPointFunction = DeclName (T.pack arg)
              }

-- | @Paths_foo@ and friends are generated at build time, so they are declared
-- in the cabal file and absent from the source tree.
isAutogen :: CabalModule.ModuleName -> Bool
isAutogen m = "Paths_" `isPrefixOf` intercalate "." (CabalModule.components m)

resolveModule :: SourceRoot -> [Path Abs Dir] -> CabalModule.ModuleName -> IO (Maybe ModuleModel)
resolveModule root sourceDirs m = do
  let candidatesWith exts =
        [ d </> rel
        | d <- sourceDirs,
          Just relative <- [moduleFileOf (moduleKeyOf m)],
          ext <- exts,
          Just rel <- [addExtension ext relative]
        ]
  haskell <- filterM isPresent (candidatesWith haskellExtensions)
  preprocessed <- filterM isPresent (candidatesWith preprocessorExtensions)
  -- Haskell first: a package may ship both, in which case the checked-in
  -- module is the one to read.
  pure $ case (haskell, preprocessed) of
    (f : _, _) -> modelFor ModuleSourceHaskell f
    ([], f : _) -> modelFor ModuleSourcePreprocessed f
    ([], []) -> Nothing
  where
    modelFor source f = do
      rp <- relPathIn root f
      pure
        ModuleModel
          { moduleModelKey = ModuleKey (T.pack (intercalate "." (CabalModule.components m))),
            moduleModelFile = f,
            moduleModelRelPath = rp,
            moduleModelSource = source,
            moduleModelRole = ModuleRoleOther
          }

-- | Whether a file is there, asked so that absence arrives as an answer rather
-- than as a 'Bool' from a separate question.
--
-- Which extension an author used is what is being asked here, so a stat is what
-- there is to ask: nothing is read until the module is parsed. 'forgivingAbsence'
-- rather than @doesFileExist@ all the same, because every other absence in this
-- tool arrives the same way and one that arrives as a 'Bool' is one somebody has
-- to remember to check.
isPresent :: Path Abs File -> IO Bool
isPresent f = isJust <$> forgivingAbsence (getModificationTime f)

haskellExtensions :: [String]
haskellExtensions = [".hs", ".lhs"]

-- | alex, happy and hsc2hs inputs. The module they declare is real and its
-- source is generated at build time, so it is neither a Haskell module to read
-- nor a module that vanished from the tree.
preprocessorExtensions :: [String]
preprocessorExtensions = [".x", ".y", ".hsc", ".chs"]

extensionText :: CabalExt.Extension -> Text
extensionText = \case
  CabalExt.EnableExtension k -> T.pack (show @CabalExt.KnownExtension k)
  CabalExt.DisableExtension k -> T.pack (concat ["No", show @CabalExt.KnownExtension k])
  CabalExt.UnknownExtension s -> T.pack s

-- | Module source files under a package's source directories that no component
-- claims.
--
-- These are invisible to every layer, so a suppression written in one would go
-- unreported by all of them, which is the silent accumulation the annotation
-- mechanism exists to prevent.
--
-- A preprocessor's input counts, spelling and all. Which extension a file has
-- decides whether hopinion reads it, never whether somebody could write a
-- suppression in it.
unclaimedSourceFiles :: PackageModel -> IO [Path Abs File]
unclaimedSourceFiles pm = do
  let claimed = S.fromList [moduleModelFile m | c <- packageModelComponents pm, m <- componentModelModules c]
  let dirs = S.toList (S.fromList (concatMap componentModelSourceDirs (packageModelComponents pm)))
  present <- concat <$> traverse moduleSourceFilesUnder dirs
  let isData :: Path Abs File -> Bool
      isData f = case stripProperPrefix (packageModelDir pm) f of
        Just rel -> isExtraSourceFile (packageModelExtraSourceFiles pm) rel
        Nothing -> False
  pure (S.toAscList (S.difference (S.fromList (filter (not . isData) present)) claimed))

-- | Lenient decoding, because an undecodable byte sequence is not the same
-- problem as a module that does not parse, and conflating them would make the
-- parse-failure signal useless.
readSource :: Path Abs File -> IO Text
readSource f = TE.decodeUtf8With TE.lenientDecode <$> BS.readFile (toFilePath f)

-- A directory holding a cabal file is somebody else's: it is its own package.
-- A declared source directory need not exist, so absence is a normal answer.
moduleSourceFilesUnder :: Path Abs Dir -> IO [Path Abs File]
moduleSourceFilesUnder dir = do
  listed <- forgivingAbsence (listDir dir)
  case listed of
    Nothing -> pure []
    Just (subs, files)
      | any (\f -> fileExtension f == Just ".cabal") files -> pure []
      | otherwise -> do
          deeper <- traverse moduleSourceFilesUnder subs
          pure (filter isModuleSource files ++ concat deeper)
  where
    isModuleSource f = fileExtension f `elem` map Just (haskellExtensions ++ preprocessorExtensions)

-- | What a cabal file declares as extra source files, which is data rather
-- than modules, so a Haskell file among them is not a module that fell out of
-- a component.
--
-- File by file, by cabal's own glob matching, rather than as the directories
-- the entries are in: a glob over a source directory, like @src/**/*.txt@,
-- says which files there are data, and taking it to mean the whole directory
-- would hide every unlisted module beside them.
data ExtraSourceFiles = ExtraSourceFiles
  { -- | The version the globs are read and matched by, since which glob
    -- syntax is allowed depends on it.
    extraSourceFilesSpec :: !CabalSpecVersion,
    -- | An entry that is not a valid glob is left out: cabal itself rejects
    -- such a package, and skipping no file for it only reports more.
    extraSourceFilesGlobs :: ![Glob]
  }

extraSourceFilesOf :: PackageDescription -> ExtraSourceFiles
extraSourceFilesOf pd =
  let spec = specVersion pd
   in ExtraSourceFiles
        { extraSourceFilesSpec = spec,
          extraSourceFilesGlobs =
            [ g
            | entry <- extraSrcFiles pd,
              Right g <- [parseFileGlob spec (getSymbolicPath entry)]
            ]
        }

-- | Whether a file, relative to the package's directory, is one the cabal file
-- declares as an extra source file.
--
-- Only an outright match counts, as it does for cabal: a file a glob would
-- match but for a second dot in its extension is one cabal leaves out too.
isExtraSourceFile :: ExtraSourceFiles -> Path Rel File -> Bool
isExtraSourceFile esf file =
  any
    ( \g -> case fileGlobMatches (extraSourceFilesSpec esf) g (toFilePath file) of
        Just (GlobMatch ()) -> True
        Just (GlobWarnMultiDot ()) -> False
        Just (GlobMissingDirectory ()) -> False
        Just (GlobMatchesDirectory ()) -> False
        Nothing -> False
    )
    (extraSourceFilesGlobs esf)

moduleKeyOf :: CabalModule.ModuleName -> ModuleKey
moduleKeyOf m = ModuleKey (T.pack (intercalate "." (CabalModule.components m)))

-- | The module a component's @main-is@ names, called what its entry point says
-- however the file is spelled.
resolveMain :: SourceRoot -> [Path Abs Dir] -> EntryPoint -> Path Rel File -> IO (Maybe ModuleModel)
resolveMain root sourceDirs entry mainIs = do
  let candidates = [d </> mainIs | d <- sourceDirs]
  existing <- filterM isPresent candidates
  pure $ case existing of
    (f : _) -> do
      rp <- relPathIn root f
      pure
        ModuleModel
          { moduleModelKey = entryPointModule entry,
            moduleModelFile = f,
            moduleModelRelPath = rp,
            moduleModelSource =
              if fileExtension f `elem` map Just preprocessorExtensions
                then ModuleSourcePreprocessed
                else ModuleSourceHaskell,
            moduleModelRole = ModuleRoleEntryPoint (entryPointFunction entry)
          }
    [] -> Nothing
