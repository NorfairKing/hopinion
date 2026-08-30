{-# LANGUAGE OverloadedStrings #-}

module Hopinion.ProjectSpec (spec) where

import Data.List (sort)
import Hopinion.Project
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

  -- The root a command is pointed at may not be there either, which is a
  -- mistake in whatever named it. It has to be a complaint rather than an
  -- exception for the reason every other one does: a producing command that
  -- dies has written no report, and producing one always succeeds.
  it "says so when the root is not a directory, rather than throwing" $ do
    root <- rootAt (resourceDir </> "no-such-directory")
    result <- discoverPackages root (sourceRootDir root)
    result `shouldBe` Left (NoDirectoryAt (sourceRootDir root))

  it "carries that into the report rather than killing the run" $ do
    root <- rootAt (resourceDir </> "no-such-directory")
    report <- runCheck shippedRules noHieDirectories root
    complaintsFailures (runReportComplaints report)
      `shouldBe` [renderDiscoveryError (NoDirectoryAt (sourceRootDir root))]

  -- A cabal file may declare a source directory that is not there, and sydtest
  -- does. Walking it for unclaimed modules must be an empty answer rather than
  -- an exception, which would kill the run.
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
  -- claiming one name is a repository nothing can reason about. A complaint
  -- about the repository, because the alternatives are a quiet overwrite and a
  -- constraint violation from inside the store.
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
