{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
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
import Hopinion.Annotation (OverBroad)
import Hopinion.Facts.Gen ()
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule (Finding)
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Run
import Path (Dir, Path, Rel, reldir, relfile, toFilePath, (</>))
import Path.IO (listDirRel, makeAbsolute)
import Test.Syd
import Test.Syd.Validity

resourceDir :: Path Rel Dir
resourceDir = [reldir|test_resources/Report|]

spec :: Spec
spec = do
  describe "Finding" $ do
    genValidSpec @Finding
  describe "OverBroad" $ do
    genValidSpec @OverBroad
  describe "ParseFailure" $ do
    genValidSpec @ParseFailure
  describe "Failure" $ do
    genValidSpec @Failure
  describe "Complaint" $ do
    genValidSpec @Complaint
  describe "Complaints" $ do
    genValidSpec @Complaints
    -- The one question a wrapper deciding whether to fail has to ask.
    it "is clean exactly when it has nothing to complain about" $
      forAllValid $ \complaints ->
        isClean complaints `shouldBe` null (complaintList complaints)

  it "has the repository the goldens are of, and the goldens" $ do
    (dirs, files) <- listDirRel resourceDir
    sort dirs `shouldBe` [[reldir|repo|]]
    sort files `shouldBe` [[relfile|every-kind.golden|], [relfile|failure.golden|]]

  it "shows a finding, a broken suppression, an unused one and an over-broad one" $
    goldenTextFile (toFilePath (resourceDir </> [relfile|every-kind.golden|])) $ do
      root <- rootAt (resourceDir </> [reldir|repo|])
      complaints <- runCheck shippedRules root
      (sources, missing) <- sourcesForReport [root] complaints
      pure (renderReport shippedRules sources (complaints <> missing))

  -- Every golden here is the plain rendering, because a golden full of escape
  -- sequences is not one a person can review. So this is what says the other
  -- rendering exists and is the one a terminal gets: without it, 'printReport'
  -- could hand a terminal the plain text and every golden would still match.
  it "colours the report for a terminal and not for a pipe" $ do
    root <- rootAt (resourceDir </> [reldir|repo|])
    complaints <- runCheck shippedRules root
    (sources, missing) <- sourcesForReport [root] complaints
    let together = complaints <> missing
    renderReportColoured shippedRules sources together `shouldSatisfy` T.isInfixOf "\ESC"
    renderReport shippedRules sources together `shouldSatisfy` not . T.isInfixOf "\ESC"

  -- A failure is what the tool could not do rather than what is wrong with the
  -- code, so it has no position and nothing to show underneath.
  it "shows a failure with no code under it" $
    pureGoldenTextFile (toFilePath (resourceDir </> [relfile|failure.golden|])) $
      renderReport
        shippedRules
        (SourceMap M.empty)
        (complaintsOf [ComplaintFailure (RepositoryUnreadable "There is no directory at /nowhere to read packages from.")])

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: Path Rel Dir -> IO SourceRoot
rootAt dir = do
  absDir <- makeAbsolute dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}
