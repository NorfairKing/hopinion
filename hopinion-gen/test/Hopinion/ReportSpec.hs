{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | What a person actually sees, pinned as golden output.
--
-- The rendering is the product for anyone who is not reading the source, so it
-- gets reviewed like one: the golden files are there to be looked at, and a
-- change to them is a change to the thing being delivered.
module Hopinion.ReportSpec (spec) where

import Data.List (sort)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Hopinion.Facts.Gen ()
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule (Finding)
import Hopinion.Rule.Gen (shippedRules)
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
  describe "Finding" $ do
    genValidSpec @Finding
    jsonSpec @Finding
  describe "ParseFailure" $ do
    genValidSpec @ParseFailure
    jsonSpec @ParseFailure
  describe "Failure" $ do
    genValidSpec @Failure
    jsonSpec @Failure
  describe "Complaint" $ do
    genValidSpec @Complaint
    jsonSpec @Complaint
  describe "Complaints" $ do
    genValidSpec @Complaints
    jsonSpec @Complaints
    -- The one question a wrapper deciding whether to fail has to ask.
    it "is clean exactly when it has nothing to complain about" $
      forAllValid $ \complaints ->
        isClean complaints `shouldBe` null (complaintList complaints)

  it "has the repository the goldens are of, and the goldens" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` ["failure.golden", "finding.golden", "repo"]

  it "shows a finding against the code it is about" $
    goldenTextFile (resourceDir </> "finding.golden") $ do
      root <- rootAt (resourceDir </> "repo")
      complaints <- runCheck shippedRules root
      (sources, missing) <- sourcesForReport [root] complaints
      pure (renderReport shippedRules sources (complaints <> missing))

  -- The golden above is the plain rendering, because a golden full of escape
  -- sequences is not one a person can review. So this is what says the other
  -- rendering exists and is the one a terminal gets: without it, 'printReport'
  -- could hand a terminal the plain text and every test here would still pass.
  it "colours the report for a terminal and not for a pipe" $ do
    root <- rootAt (resourceDir </> "repo")
    complaints <- runCheck shippedRules root
    (sources, missing) <- sourcesForReport [root] complaints
    let together = complaints <> missing
    renderReportColoured shippedRules sources together `shouldSatisfy` T.isInfixOf "\ESC"
    renderReport shippedRules sources together `shouldSatisfy` not . T.isInfixOf "\ESC"

  -- A failure is what the tool could not do rather than what is wrong with the
  -- code, so it has no position and nothing to show underneath.
  it "shows a failure with no code under it" $
    pureGoldenTextFile (resourceDir </> "failure.golden") $
      renderReport
        shippedRules
        (SourceMap M.empty)
        (complaintsOf [ComplaintFailure (RepositoryUnreadable "There is no directory at /nowhere to read packages from.")])

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: FilePath -> IO SourceRoot
rootAt dir = do
  absDir <- resolveDir' dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}
