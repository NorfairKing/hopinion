{-# LANGUAGE OverloadedStrings #-}

-- | What a person actually sees, pinned as golden output.
--
-- The rendering is the product for anyone who is not reading the source, so it
-- gets reviewed like one: the golden files are there to be looked at, and a
-- change to them is a change to the thing being delivered.
module Hopinion.ReportSpec (spec) where

import Data.List (sort)
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Run
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Syd

resourceDir :: FilePath
resourceDir = "test_resources/Report"

spec :: Spec
spec = do
  it "has the repository the goldens are of, and the goldens" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` ["every-kind.golden", "failure.golden", "repo"]

  it "shows a finding, a broken suppression, an unused one and an over-broad one" $
    goldenTextFile (resourceDir </> "every-kind.golden") $ do
      let dir = resourceDir </> "repo"
      report <- runCheck SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
      sources <- sourcesForReport [SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}] report
      pure (renderReport sources report)

  -- A failure is what the tool could not do rather than what is wrong with the
  -- code, so it has no position and nothing to show underneath.
  it "shows a failure with no code under it" $
    pureGoldenTextFile (resourceDir </> "failure.golden") $
      renderReport
        emptySourceMap
        emptyReport {runReportFailures = ["No facts for expected package lonely."]}
