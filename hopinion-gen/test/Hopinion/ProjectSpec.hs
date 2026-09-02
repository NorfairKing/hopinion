{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Hopinion.ProjectSpec (spec) where

import Data.List (sort)
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Run
import Path (Dir, Path, Rel, reldir, (</>))
import Path.IO (listDirRel, makeAbsolute)
import Test.Syd

resourceDir :: Path Rel Dir
resourceDir = [reldir|test_resources/Project|]

spec :: Spec
spec = do
  it "has a project for each way discovery can be given something it cannot read" $ do
    (dirs, files) <- listDirRel resourceDir
    files `shouldBe` []
    sort dirs `shouldBe` [[reldir|absent-source-dir|], [reldir|duplicate-package|]]

  -- The root a command is pointed at may not be there either, which is a
  -- mistake in whatever named it. It has to be a complaint rather than an
  -- exception for the reason every other one does: a producing command that
  -- dies has written no report, and producing one always succeeds.
  it "says so when the root is not a directory, rather than throwing" $ do
    root <- rootAt (resourceDir </> [reldir|no-such-directory|])
    result <- discoverPackages root (sourceRootDir root)
    result `shouldBe` Left (NoDirectoryAt (sourceRootDir root))

  it "carries that into the report rather than killing the run" $ do
    root <- rootAt (resourceDir </> [reldir|no-such-directory|])
    report <- runCheck shippedRules root
    [t | ComplaintFailure t <- complaintList report]
      `shouldBe` [RepositoryUnreadable (renderDiscoveryError (NoDirectoryAt (sourceRootDir root)))]

  -- A cabal file may declare a source directory that is not there, and sydtest
  -- does. Walking it for unclaimed modules must be an empty answer rather than
  -- an exception, which would kill the run.
  it "reads a package whose cabal file declares a source directory that is not there" $ do
    let dir = resourceDir </> [reldir|absent-source-dir|]
    report <- runCheck shippedRules =<< rootAt dir
    report `shouldBe` mempty

  -- A package name is what every fact is filed under, so two cabal files
  -- claiming one name is a repository nothing can reason about. A complaint
  -- about the repository, because the alternative is a quiet overwrite.
  it "fails when two packages are called the same thing, naming both cabal files" $ do
    let dir = resourceDir </> [reldir|duplicate-package|]
    report <- runCheck shippedRules =<< rootAt dir
    [renderFailure t | ComplaintFailure t <- complaintList report]
      `shouldBe` [ "Two packages are called thing and one name is all the facts of either \
                   \can be filed under: first/thing.cabal second/thing.cabal"
                 ]

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: Path Rel Dir -> IO SourceRoot
rootAt dir = do
  absDir <- makeAbsolute dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}
