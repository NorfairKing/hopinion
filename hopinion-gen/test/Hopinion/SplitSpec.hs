{-# LANGUAGE OverloadedStrings #-}

-- | The property that keeps the split honest: running through fact files on
-- disk must find exactly what running in one process finds.
--
-- This is what catches the whole class of bug the split introduces, where a
-- project rule reads a fact that is sitting in memory in the all-in-one path
-- and that extraction never serialises.
module Hopinion.SplitSpec (spec) where

import qualified Data.ByteString.Lazy as LB
import Data.List (sortOn)
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry
import Hopinion.Run
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

spec :: Spec
spec = mapM_ splitSpec projectFixtures

projectFixtures :: [FilePath]
projectFixtures =
  [ "test/fixtures/annotation",
    "test/fixtures/test~genvalidspec-per-genvalid/good",
    "test/fixtures/test~genvalidspec-per-genvalid/bad",
    "test/fixtures/hs~genvalid-in-gen-package/good",
    "test/fixtures/hs~genvalid-in-gen-package/bad"
  ]

splitSpec :: FilePath -> Spec
splitSpec dir =
  it dir $ withSystemTempDirectory "hopinion-split" $ \tmp -> do
    let root = SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
    inOneProcess <- runCheck root
    eModels <- discoverPackages root dir
    case eModels of
      Left err -> expectationFailure (T.unpack err)
      Right models -> do
        names <- mapM (writeFacts tmp root) models
        throughFiles <-
          runProjectCommand
            [tmp </> T.unpack n ++ ".json" | n <- names]
            names
        runReportFailures throughFiles `shouldBe` []
        projectFindings throughFiles `shouldBe` projectFindings inOneProcess
  where
    projectFindings report =
      sortOn
        key
        [ f
        | f <- runReportFindings report,
          ruleLevel (ruleFor (findingRule f)) == LevelProject
        ]
    key f = (findingSpan f, ruleIdText (findingRule f), findingMessage f)

writeFacts :: FilePath -> SourceRoot -> PackageModel -> IO T.Text
writeFacts tmp root pm = do
  facts <- buildPackageFacts root pm
  let name = packageNameText (packageModelName pm)
  LB.writeFile (tmp </> T.unpack name ++ ".json") (encodeFacts facts)
  pure name
