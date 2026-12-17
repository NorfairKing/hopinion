{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The helpers that build specs, which is the one kind of test helper that is
-- better as a function than as a let-binding.
--
-- A spec-building helper is what makes a suite where adding a rule adds
-- resources and no test code, so it is worth naming, worth a type signature and
-- worth reading on its own. What it may not be is a top-level binding in a test
-- file, where nothing can reach it and nothing distinguishes it from a helper
-- that hides what a test asserts. Here it is neither: a module of its own that
-- the test files import.
module Hopinion.TestUtils
  ( resourcesDir,
    specDir,
    ownedSpec,
    ruleResourcesDir,
    ruleSpec,
    checkBuilt,
    packagesIn,
    withArtifacts,
  )
where

import Control.Monad (forM, unless)
import Data.List (isPrefixOf, nub, sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Facts.Component
import Hopinion.Facts.Name
import Hopinion.Project
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Rule.Id
import Hopinion.Run
import Path
  ( Dir,
    File,
    Path,
    Rel,
    addExtension,
    dirname,
    fileExtension,
    filename,
    parent,
    parseRelDir,
    parseRelFile,
    reldir,
    relfile,
    stripProperPrefix,
    toFilePath,
    (</>),
  )
import Path.IO (ensureDir, forgivingAbsence, getCurrentDir, listDir, listDirRel, makeAbsolute, withSystemTempDir)
import System.Exit (ExitCode (..))
-- [allow:HsNoFilePath] path renders a directory's name with a separator after
-- it and has nothing that names a file after a directory, so the separator has
-- to come off the rendering with System.FilePath.
import System.FilePath (dropTrailingPathSeparator)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcess)
import Test.Syd

-- | Everything any spec reads, which is what 'ownedSpec' holds to belonging to
-- exactly one of them.
resourcesDir :: Path Rel Dir
resourcesDir = [reldir|test_resources|]

specDir :: Path Rel Dir
specDir = [reldir|test/Hopinion|]

-- | One directory of resources, and the spec that has to be reading it.
ownedSpec :: [Path Rel File] -> Path Rel Dir -> Spec
ownedSpec specs entry =
  -- A directory's name and the first half of its spec's name are the same word,
  -- and the separator a directory's rendering ends in is the only thing between
  -- them.
  let name :: String
      name = dropTrailingPathSeparator (toFilePath (dirname entry))
   in it (unwords [name, concat ["belongs to Hopinion.", name, "Spec"]]) $ do
        expected <- parseRelFile (concat [name, "Spec.hs"])
        if expected `elem` specs
          then pure ()
          else
            expectationFailure
              ( unwords
                  [ "The resources in",
                    toFilePath (resourcesDir </> entry),
                    "have no spec.",
                    "Either read them from",
                    toFilePath (specDir </> expected),
                    "or delete them."
                  ]
              )

-- | A directory per rule, named after it, holding the code that rule must and
-- must not report on. The name is a plain one now that ids are PascalCase with
-- nothing in them a directory name cannot hold.
ruleResourcesDir :: Path Rel Dir
ruleResourcesDir = [reldir|test_resources/Rule|]

-- | What a resource in a rule's directory is for: code the rule must stay quiet
-- about, or code it must report on. A name that says neither is an error, so
-- nothing can sit in a rule's directory without a test over it.
data ResourceCase
  = ResourceCaseClean
  | ResourceCaseDirty
  deriving stock (Show, Eq, Ord)

-- | Read off the name alone, so it answers the same for the directory of a
-- project case, the module of a module case, and the golden beside either.
--
-- A prefix test, which is what lets a directory's name be asked without its
-- trailing separator getting in the way.
caseOf :: Path Rel t -> Maybe ResourceCase
caseOf name
  | "good" `isPrefixOf` toFilePath name = Just ResourceCaseClean
  | "bad" `isPrefixOf` toFilePath name = Just ResourceCaseDirty
  | otherwise = Nothing

-- | Everything one rule is held to: that it has both kinds of resource, and
-- what it says about each of them.
ruleSpec :: Rule -> Spec
ruleSpec r =
  let rid = ruleId r
   in describe (T.unpack (unRuleId rid)) $ do
        dir <- runIO ((ruleResourcesDir </>) <$> ruleDirName rid)

        -- A rule with only clean resources would pass while never firing, and a
        -- rule with only dirty ones would pass while firing on everything, so
        -- both have to be there. Written as one assertion over the whole
        -- listing, so a resource named for neither fails here rather than
        -- sitting unread.
        it "has a clean case and a dirty one, and nothing else" $ do
          (dirs, files) <- listDirRel dir
          sort (nub (map caseOf dirs ++ map caseOf files))
            `shouldBe` [Just ResourceCaseClean, Just ResourceCaseDirty]

        case ruleLevel r of
          -- A module rule can also be given a repository, for a case that
          -- turns on where the module sits rather than on what it says.
          LevelModule -> do
            scenarioDir dir (moduleScenario rid . (dir </>))
            projectScenarios rid dir
          LevelPackage -> projectScenarios rid dir
          LevelProject -> projectScenarios rid dir
          LevelRepository -> repositoryScenarios rid dir

-- | A rule's own directory name, which is its id.
ruleDirName :: RuleId -> IO (Path Rel Dir)
ruleDirName = parseRelDir . T.unpack . unRuleId

-- | One module, and beside it the golden of what the rule makes of it.
--
-- The golden rather than only its emptiness, because "reports something" is
-- satisfied by a rule that reports the wrong line, about the wrong declaration,
-- with the wrong sentence in it, and the suppression a reader is offered is
-- built out of two of those.
moduleScenario :: RuleId -> Path Rel File -> Spec
moduleScenario rid file
  | fileExtension file /= Just ".hs" =
      it "is a golden belonging to a case beside it" $ do
        fileExtension file `shouldBe` Just ".golden"
        caseOf (filename file) `shouldNotBe` Nothing
  | otherwise = do
      golden <- runIO (addExtension ".golden" file)

      it "reports what the golden says" $
        goldenTextFile (toFilePath golden) (renderedFindingsInModule rid file)

      case caseOf (filename file) of
        Just ResourceCaseClean ->
          it "reports nothing" $ do
            fs <- findingsInModule rid file
            fs `shouldBe` []
        Just ResourceCaseDirty ->
          it "reports something" $ do
            fs <- findingsInModule rid file
            fs `shouldNotBe` []
        Nothing ->
          it
            "is named for what it is a case of"
            (expectationFailure (unwords ["Neither a good nor a bad case:", toFilePath file]) :: IO ())

      -- A rule reads structure, so reformatting the code must not change what
      -- it says about it. The spans move and the messages do not, so the
      -- messages are what is compared.
      unless (filename file `elem` formatSensitive) $
        it "says the same thing after ormolu" $ do
          before' <- map findingMessage <$> findingsInModule rid file
          original <- TIO.readFile (toFilePath file)
          formatted <-
            T.pack
              <$> readProcess "ormolu" ["--stdin-input-file", toFilePath file] (T.unpack original)
          facts <- factsForSource shippedRules file [] ComponentKindLib formatted
          let after' =
                [ findingMessage f
                | f <- complaintsFindings (runModuleLayer shippedRules facts),
                  findingRule f == rid
                ]
          after' `shouldBe` before'

-- | Resources ormolu cannot round-trip: either their layout is the thing under
-- test, so ormolu would be rewriting the case rather than reformatting it, or
-- ormolu turns them into code that no longer parses.
-- By file name alone, so a name here exempts every rule's resource of that
-- name.
--
-- A single-guard pattern binding in a let is the second kind: ormolu 0.8.0.2
-- moves the guard to where the parser no longer accepts it.
formatSensitive :: [Path Rel File]
formatSensitive = [[relfile|bad-one-guard.hs|]]

-- | A rule above the module level needs a whole repository per case rather than
-- a module, as does a module rule for a case about where a module sits, and
-- @scenarioDir@ enumerates files, so the enumeration is here.
projectScenarios :: RuleId -> Path Rel Dir -> Spec
projectScenarios rid dir = do
  entries <- runIO (subdirectoriesOf dir)
  mapM_ (projectScenario rid . (dir </>)) entries

projectScenario :: RuleId -> Path Rel Dir -> Spec
projectScenario rid project =
  describe (toFilePath (dirname project)) $ do
    golden <- runIO (goldenBeside project)

    it "reports what the golden says" $
      goldenTextFile (toFilePath golden) (renderedFindingsInProject rid project)

    case caseOf (dirname project) of
      Just ResourceCaseClean ->
        it "reports nothing" $ do
          fs <- findingsInProject rid project
          fs `shouldBe` []
      Just ResourceCaseDirty ->
        it "reports something" $ do
          fs <- findingsInProject rid project
          fs `shouldNotBe` []
      Nothing ->
        it
          "is named for what it is a case of"
          (expectationFailure (unwords ["Neither a good nor a bad case:", toFilePath project]) :: IO ())

-- | A rule about the repository's files is given a directory per case too,
-- and is run over it directly: nothing in it has to build, since such a rule
-- reads files rather than code.
repositoryScenarios :: RuleId -> Path Rel Dir -> Spec
repositoryScenarios rid dir = do
  entries <- runIO (subdirectoriesOf dir)
  mapM_ (repositoryScenario rid . (dir </>)) entries

repositoryScenario :: RuleId -> Path Rel Dir -> Spec
repositoryScenario rid repo =
  describe (toFilePath (dirname repo)) $ do
    golden <- runIO (goldenBeside repo)

    it "reports what the golden says" $
      goldenTextFile (toFilePath golden) $ do
        fs <- findingsInRepository rid repo
        let report = complaintsOf (map ComplaintRepositoryFinding (sortOn repositoryFindingSpan fs))
        (sources, missing) <- flip sourcesForRepositoryReport report =<< makeAbsolute repo
        pure (renderReportColoured shippedRules sources (report <> missing))

    case caseOf (dirname repo) of
      Just ResourceCaseClean ->
        it "reports nothing" $ do
          fs <- findingsInRepository rid repo
          fs `shouldBe` []
      Just ResourceCaseDirty ->
        it "reports something" $ do
          fs <- findingsInRepository rid repo
          fs `shouldNotBe` []
      Nothing ->
        it
          "is named for what it is a case of"
          (expectationFailure (unwords ["Neither a good nor a bad case:", toFilePath repo]) :: IO ())

findingsInRepository :: RuleId -> Path Rel Dir -> IO [RepositoryFinding]
findingsInRepository rid dir = do
  report <- runRepositoryCommand shippedRules =<< makeAbsolute dir
  pure [f | f <- complaintsRepositoryFindings report, repositoryFindingRule f == rid]

-- | The scenarios, which are the directories: a rule above the module level is
-- given a repository per case, and the goldens beside them are files.
--
-- Empty rather than an exception when the directory is absent, so a rule whose
-- resources are missing fails the listing test with a message rather than
-- taking the suite down at definition time.
--
-- One listing rather than a question per entry: 'listDirRel' already separates
-- the directories from the files, so nothing here has to ask about each one and
-- get an answer that was true a moment ago.
subdirectoriesOf :: Path Rel Dir -> IO [Path Rel Dir]
subdirectoriesOf dir = do
  listed <- forgivingAbsence (listDirRel dir)
  pure $ case listed of
    Nothing -> []
    Just (dirs, _) -> sort dirs

-- | The golden for a project case, which is a file beside the directory rather
-- than inside it, so that adding a case adds a directory and a file and no test
-- code.
--
-- The separator has to come off by hand: a directory's name and a file's name
-- are the same word here, and @path@ has nothing that reads one as the other.
goldenBeside :: Path Rel Dir -> IO (Path Rel File)
goldenBeside project = do
  name <- parseRelFile (dropTrailingPathSeparator (toFilePath (dirname project)))
  addExtension ".golden" (parent project </> name)

-- | The findings drawn against the code they point at, which is the rendering a
-- person is shown at the end of a run.
--
-- Spans and messages alone did not review: reading @8:1-9:36@ off a golden and
-- resolving it against the resource by hand is work nobody does, so a rule
-- underlining half of the instance it named read the same as one underlining
-- all of it. Drawn, the wrong span is the wrong code with a line under it.
--
-- What this no longer pins is the scope key, which is what a suppression is
-- matched on and which the rendering does not show. The hint under each finding
-- names the place a suppression has to go, which is the half of that a reader
-- can act on.
--
-- Sorted by span, because the order findings arrive in is the order a query
-- returned them.
renderedFindings :: SourceRoot -> [Finding] -> IO Text
renderedFindings root fs = do
  let report = complaintsOf (map ComplaintFinding (sortOn findingSpan fs))
  (sources, missing) <- sourcesForReport [root] report
  pure (renderReportColoured shippedRules sources (report <> missing))

findingsInModule :: RuleId -> Path Rel File -> IO [Finding]
findingsInModule rid file = do
  report <- runModuleLayer shippedRules <$> factsForFile shippedRules file [] ComponentKindLib
  pure [f | f <- complaintsFindings report, findingRule f == rid]

-- | A module case names its resource the way the suite was invoked, relative to
-- the package directory, so that directory is the root its findings are read
-- against.
renderedFindingsInModule :: RuleId -> Path Rel File -> IO Text
renderedFindingsInModule rid file = do
  here <- getCurrentDir
  let root =
        SourceRoot
          { sourceRootDir = here,
            sourceRootPrefix = Nothing
          }
  renderedFindings root =<< findingsInModule rid file

findingsInProject :: RuleId -> Path Rel Dir -> IO [Finding]
findingsInProject rid dir = do
  report <- checkBuilt shippedRules =<< rootAt dir
  [t | ComplaintFailure t <- unComplaints report] `shouldBe` []
  pure [f | f <- complaintsFindings report, findingRule f == rid]

renderedFindingsInProject :: RuleId -> Path Rel Dir -> IO Text
renderedFindingsInProject rid dir = do
  root <- rootAt dir
  renderedFindings root =<< findingsInProject rid dir

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: Path Rel Dir -> IO SourceRoot
rootAt dir = do
  absDir <- makeAbsolute dir
  pure
    SourceRoot
      { sourceRootDir = absDir,
        sourceRootPrefix = Nothing
      }

-- | A repository checked the way the check builders check it: each package on
-- its own into an output of its own, then the project over those outputs, all
-- over what a build of it leaves behind.
--
-- The facts cross a file on the way, as they do between derivations, so a fact
-- a project rule needs and extraction does not write is a test failure here.
checkBuilt :: RuleSet -> SourceRoot -> IO Complaints
checkBuilt rs root = do
  packages <- packagesIn root
  withArtifacts packages $ \hie -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
    outputs <- forM packages $ \pm -> do
      out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
      report <- runPackageCommand rs hie root (packageModelDir pm) out
      (sources, _) <- sourcesForReport [root] report
      writeReportTo rs out sources report
      pure out
    runProjectCommand
      rs
      hie
      outputs
      (map (unPackageName . packageModelName) packages)
      (tmp </> [reldir|project|])

-- | Every package of a repository: each directory directly under it that holds
-- a cabal file, which is how a flake names them to the check builders.
packagesIn :: SourceRoot -> IO [PackageModel]
packagesIn root = do
  (dirs, _) <- listDir (sourceRootDir root)
  fmap (sortOn packageModelName . catMaybes) . forM dirs $ \dir -> do
    read' <- readPackageIn root dir
    case read' of
      Right pm -> pure (Just pm)
      Left (DiscoveryErrorNoCabalFileIn _) -> pure Nothing
      Left err -> expectationFailure (T.unpack (renderDiscoveryError err))

-- | What a build of these packages leaves behind, for as long as the action
-- runs.
--
-- One tree per component, as nix/hie.nix collects them, because
-- every component with a @main-is@ writes a @Main.hie@.
-- Each component is handed every library's source directories, since a
-- resource names no package set to find its sibling packages in.
-- GHC is run from the package directory with paths relative to it, which is
-- how cabal runs it and so what a @.hie@ file's source path is matched against.
--
-- A resource that does not compile fails the test, because a build of it
-- would.
-- Packages with nothing to compile still get a tree, an empty one, which is
-- what a build of them leaves.
withArtifacts :: [PackageModel] -> (HieDirectories -> IO a) -> IO a
withArtifacts packages act = withSystemTempDir "hopinion-artifacts" $ \tmp -> do
  let components = [(pm, c) | pm <- packages, c <- packageModelComponents pm]
  let libraryDirs =
        [ d
        | (_, c) <- components,
          componentModelKind c == ComponentKindLib,
          d <- componentModelSourceDirs c
        ]
  trees <- forM (zip [0 :: Int ..] components) $ \(i, (pm, c)) -> do
    tree <- (tmp </>) <$> parseRelDir (show i)
    ensureDir tree
    targets <-
      forM
        [mm | mm <- componentModelModules c, moduleModelSource mm == ModuleSourceHaskell]
        (stripProperPrefix (packageModelDir pm) . moduleModelFile)
    unless (null targets) $ do
      (code, out, err) <-
        readCreateProcessWithExitCode
          ( proc
              "ghc"
              ( concat
                  [ ["-v0", "-fno-code", "-fwrite-interface", "-fwrite-ide-info"],
                    ["-outputdir", toFilePath tree, "-hiedir", toFilePath tree],
                    [concat ["-i", toFilePath d] | d <- nub (componentModelSourceDirs c ++ libraryDirs)],
                    [concat ["-X", T.unpack e] | e <- componentModelDefaultExtensions c],
                    map toFilePath targets
                  ]
              )
          )
            { cwd = Just (toFilePath (packageModelDir pm))
            }
          ""
      case code of
        ExitSuccess -> pure ()
        ExitFailure _ ->
          expectationFailure
            (unlines ["A resource does not compile, so no build of it could be checked:", out, err])
    pure tree
  act (HieDirectories (fromMaybe (tmp :| []) (NE.nonEmpty trees)))
