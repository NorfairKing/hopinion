{-# LANGUAGE OverloadedStrings #-}

module Hopinion.ProjectSpec (spec) where

import Data.List (sort)
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Run
import Path.IO (resolveDir')
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Syd

resourceDir :: FilePath
resourceDir = "test_resources/Project"

spec :: Spec
spec = do
  it "has a project for each way discovery can be given something it cannot read" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` ["absent-module", "absent-source-dir", "duplicate-package"]

  -- A cabal file may declare a source directory that is not there, and
  -- sydtest does. Walking it for unclaimed modules used to be an exception
  -- rather than an empty answer, which killed the run.
  it "reads a package whose cabal file declares a source directory that is not there" $ do
    let dir = resourceDir </> "absent-source-dir"
    report <- runCheck shippedRules noHieDirectories =<< rootAt dir
    runReportComplaints report `shouldBe` mempty

  -- Absent input is an error, never an empty set.
  --
  -- A module the cabal file declares and the tree does not have would otherwise
  -- vanish from the index, and every project rule would then reason over an
  -- instance table with a hole in it and find nothing wrong.
  it "fails when a declared module is missing from the tree, naming it" $ do
    let dir = resourceDir </> "absent-module"
    report <- runCheck shippedRules noHieDirectories =<< rootAt dir
    complaintsFailures (runReportComplaints report)
      `shouldBe` ["Package thing declares module Vanished in lib but its facts do not cover it"]

  -- A package name is what every fact is filed under, so two cabal files
  -- claiming one name is a repository nothing can reason about. It has to be a
  -- complaint about the repository: it was a quiet overwrite once and a
  -- constraint violation from inside the store once, and neither is something a
  -- person can act on.
  it "fails when two packages are called the same thing, naming both cabal files" $ do
    let dir = resourceDir </> "duplicate-package"
    report <- runCheck shippedRules noHieDirectories =<< rootAt dir
    complaintsFailures (runReportComplaints report)
      `shouldBe` [ "Two packages are called thing and one name is all the facts of either \
                   \can be filed under: first/thing.cabal second/thing.cabal"
                 ]

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: FilePath -> IO SourceRoot
rootAt dir = do
  absDir <- resolveDir' dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}
