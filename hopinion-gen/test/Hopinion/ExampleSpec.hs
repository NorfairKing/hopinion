{-# LANGUAGE OverloadedStrings #-}

-- | The two example repositories the Nix end to end tests drive through the
-- derivations, checked here in one process first.
--
-- Everything nix/e2e.nix asserts about these projects rests on properties of
-- the projects themselves: which packages they hold, which layer each finding
-- comes from, and which file the path check greps for. Those properties are
-- cheap to check here and expensive to check there, so they are checked here,
-- and a change to an example fails in seconds rather than after a Nix build.
module Hopinion.ExampleSpec (spec) where

import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry
import Hopinion.Run
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Syd

resourceDir :: FilePath
resourceDir = "test_resources/Example"

spec :: Spec
spec = do
  it "has the two examples nix/e2e.nix names, and the golden of the dirty one" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` ["clean", "dirty", "dirty.golden"]

  describe "clean" $
    it "passes every check, which is what the Nix builders assert of it" $ do
      report <- runCheck (rootAt (resourceDir </> "clean"))
      complaintsIn report `shouldBe` emptyReport

  describe "dirty" $ do
    -- The Nix check compares eval-time discovery against this same list, so it
    -- is stated here too rather than only there.
    it "holds the three packages discovery must find" $ do
      let dir = resourceDir </> "dirty"
      eModels <- discoverPackages (rootAt dir) dir
      case eModels of
        Left err -> expectationFailure (T.unpack err)
        Right models ->
          sort (map packageModelName models)
            `shouldBe` [PackageName "lonely", PackageName "thing", PackageName "thing-gen"]

    -- Each builder needs something to fail on, and they fail at different
    -- levels, so an example that lost a level would leave one of them green
    -- whatever the tool did.
    it "fails at every level" $ do
      report <- runCheck (rootAt (resourceDir </> "dirty"))
      runReportFailures report `shouldBe` []
      sort (nub (map (ruleLevel . ruleFor . findingRule) (runReportFindings report)))
        `shouldBe` [LevelModule, LevelPackage, LevelProject]

    -- The golden is where the file name the Nix path check greps for is
    -- visible, so a rename of it here shows up as a change to this file.
    it "reports what the Nix checks read back" $
      goldenTextFile (resourceDir </> "dirty.golden") (renderedReportFor (resourceDir </> "dirty"))

-- | Everything a run has to complain about, with the counts and inventories
-- that are true of a clean run too left out, so that "nothing to complain
-- about" is one assertion against 'emptyReport' rather than a field at a time.
complaintsIn :: RunReport -> RunReport
complaintsIn report =
  report
    { runReportAbstentions = [],
      runReportAnnotations = [],
      runReportRulesRun = []
    }

renderedReportFor :: FilePath -> IO Text
renderedReportFor dir = do
  report <- runCheck (rootAt dir)
  sources <- sourcesForReport [rootAt dir] report
  pure (renderReport sources report)

rootAt :: FilePath -> SourceRoot
rootAt dir = SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
