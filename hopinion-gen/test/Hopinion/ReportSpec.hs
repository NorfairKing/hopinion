{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | What a person actually sees, pinned as golden output.
--
-- The rendering is the product for anyone who is not reading the source, so it
-- gets reviewed like one: the golden files are there to be looked at, and a
-- change to them is a change to the thing being delivered.
module Hopinion.ReportSpec (spec) where

import Data.List (sort)
import Hopinion.Annotation (OverBroad)
import Hopinion.Facts.Gen ()
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Rule (Abstention, AbstentionReason, Finding)
import Hopinion.Run
import Path.IO (resolveDir')
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson

resourceDir :: FilePath
resourceDir = "test_resources/Report"

spec :: Spec
spec = do
  -- A report crosses a process boundary the same way facts do, so it is held to
  -- the same standard.
  describe "Finding" $ do
    genValidSpec @Finding
    jsonSpec @Finding
  describe "AbstentionReason" $ do
    genValidSpec @AbstentionReason
    jsonSpec @AbstentionReason
  describe "Abstention" $ do
    genValidSpec @Abstention
    jsonSpec @Abstention
  describe "OverBroad" $ do
    genValidSpec @OverBroad
    jsonSpec @OverBroad
  describe "Complaints" $ do
    genValidSpec @Complaints
    jsonSpec @Complaints
  describe "RunStats" $ do
    genValidSpec @RunStats
    jsonSpec @RunStats
  describe "RunReport" $ do
    genValidSpec @RunReport
    jsonSpec @RunReport
    it "round trips through the bytes a report directory holds" $
      forAllValid $ \report ->
        decodeReport (encodeReport report) `shouldBe` Right report
    -- The one question a wrapper deciding whether to fail has to ask, and it
    -- must not depend on anything a clean run also has.
    it "is clean exactly when it has nothing to complain about" $
      forAllValid $ \stats ->
        isClean (statsReport stats) `shouldBe` True

  it "has the repository the goldens are of, and the goldens" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` ["every-kind.golden", "failure.golden", "repo"]

  it "shows a finding, a broken suppression, an unused one and an over-broad one" $
    goldenTextFile (resourceDir </> "every-kind.golden") $ do
      root <- rootAt (resourceDir </> "repo")
      report <- runCheck noHieDirectories root
      (sources, missing) <- sourcesForReport [root] report
      pure (renderReport sources (report <> complaintsReport missing))

  -- A failure is what the tool could not do rather than what is wrong with the
  -- code, so it has no position and nothing to show underneath.
  it "shows a failure with no code under it" $
    pureGoldenTextFile (resourceDir </> "failure.golden") $
      renderReport
        emptySourceMap
        (failedReport "No facts for expected package lonely.")

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: FilePath -> IO SourceRoot
rootAt dir = do
  absDir <- resolveDir' dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}
