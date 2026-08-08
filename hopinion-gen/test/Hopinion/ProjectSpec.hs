{-# LANGUAGE OverloadedStrings #-}

module Hopinion.ProjectSpec (spec) where

import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Run
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Syd

resourceDir :: FilePath
resourceDir = "test_resources/Project"

spec :: Spec
spec = do
  it "has a project for each way discovery can be given something it cannot read" $ do
    entries <- listDirectory resourceDir
    entries `shouldBe` ["absent-module"]

  -- Absent input is an error, never an empty set.
  --
  -- A module the cabal file declares and the tree does not have would otherwise
  -- vanish from the index, and every project rule would then reason over an
  -- instance table with a hole in it and find nothing wrong.
  it "fails when a declared module is missing from the tree, naming it" $ do
    let dir = resourceDir </> "absent-module"
    report <- runCheck SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
    complaintsFailures (runReportComplaints report)
      `shouldBe` ["Package thing declares module Vanished but its facts do not cover it"]
