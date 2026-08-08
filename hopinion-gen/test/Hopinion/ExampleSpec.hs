{-# LANGUAGE OverloadedStrings #-}

-- | The two example repositories the Nix end to end tests drive through the
-- derivations, checked here in one process first.
--
-- Everything nix/e2e.nix asserts about these projects rests on properties of
-- the projects themselves: which packages they hold, and which layer each
-- finding comes from. Those properties are cheap to check here and expensive to
-- check there, so they are checked here, and a change to an example fails in
-- seconds rather than after a Nix build.
module Hopinion.ExampleSpec (spec) where

import Data.List (nub, sort)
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
  it "has the two examples nix/e2e.nix names" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` ["clean", "dirty"]

  describe "clean" $
    it "passes every check, which is what the Nix builders assert of it" $ do
      report <- runCheck (rootAt (resourceDir </> "clean"))
      runReportFailures report `shouldBe` []
      runReportFindings report `shouldBe` []
      runReportUnused report `shouldBe` []
      runReportProblems report `shouldBe` []

  describe "dirty" $ do
    -- The Nix check compares eval-time discovery against this same list, so it
    -- is stated here too rather than only there.
    it "holds the three packages discovery must find" $ do
      let dir = resourceDir </> "dirty"
      eModels <- discoverPackages (rootAt dir) dir
      case eModels of
        Left err -> expectationFailure (T.unpack err)
        Right models ->
          sort (map (packageNameText . packageModelName) models)
            `shouldBe` ["lonely", "thing", "thing-gen"]

    it "fails at every level, so every builder has something to fail on" $ do
      report <- runCheck (rootAt (resourceDir </> "dirty"))
      runReportFailures report `shouldBe` []
      sort (nub (map (ruleLevel . ruleFor . findingRule) (runReportFindings report)))
        `shouldBe` [LevelModule, LevelPackage, LevelProject]

    -- The one thing only a Nix run can get wrong is the path prefix, and the
    -- check that it is right greps the output for this file.
    it "reports the finding the path check looks for in thing/src/Thing.hs" $ do
      report <- runCheck (rootAt (resourceDir </> "dirty"))
      map (relPathText . spanFile . findingSpan) (runReportFindings report)
        `shouldContain` ["thing/src/Thing.hs"]

rootAt :: FilePath -> SourceRoot
rootAt dir = SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
