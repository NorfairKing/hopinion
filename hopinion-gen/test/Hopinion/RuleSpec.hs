{-# LANGUAGE OverloadedStrings #-}

-- | One spec for every rule, so that adding a rule adds resources and no test
-- code. It also carries the meta-properties, which therefore cost nothing per
-- rule either.
module Hopinion.RuleSpec (spec) where

import qualified Data.ByteString.Lazy as LB
import Data.List (sort, sortOn)
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry
import Hopinion.Run
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

-- | A directory per rule, named after it, holding the code that rule must and
-- must not report on. The name is a plain one now that ids are PascalCase with
-- nothing in them a directory name cannot hold.
resourceDir :: FilePath
resourceDir = "test_resources/Rule"

spec :: Spec
spec = do
  -- Both directions at once: a rule with no resources fails here, and so does a
  -- directory left behind by a renamed or deleted rule.
  it "has one resource directory per rule and no others" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` sort (map (T.unpack . ruleIdText) allRuleIds)

  mapM_ ruleSpec allRuleIds

ruleSpec :: RuleId -> Spec
ruleSpec rid =
  describe (T.unpack (ruleIdText rid)) $ do
    let dir = resourceDir </> T.unpack (ruleIdText rid)
    case ruleLevel (ruleFor rid) of
      LevelModule -> do
        it "finds nothing in its good module" $ do
          fs <- moduleFindings rid (dir </> "good.hs")
          fs `shouldBe` []
        it "finds something in its bad module" $ do
          fs <- moduleFindings rid (dir </> "bad.hs")
          fs `shouldNotBe` []
      LevelPackage -> do
        it "finds nothing in its good project" $ do
          fs <- projectFindings rid (dir </> "good")
          fs `shouldBe` []
        it "finds something in its bad project" $ do
          fs <- projectFindings rid (dir </> "bad")
          fs `shouldNotBe` []
      LevelProject -> do
        it "finds nothing in its good project" $ do
          fs <- projectFindings rid (dir </> "good")
          fs `shouldBe` []
        it "finds something in its bad project" $ do
          fs <- projectFindings rid (dir </> "bad")
          fs `shouldNotBe` []
        it "finds the same in its good project through fact files" $
          splitAgrees (dir </> "good")
        it "finds the same in its bad project through fact files" $
          splitAgrees (dir </> "bad")

moduleFindings :: RuleId -> FilePath -> IO [Finding]
moduleFindings rid path = do
  exists <- doesFileExist path
  if exists
    then do
      report <- runModuleCommand path [] ComponentLib
      pure [f | f <- runReportFindings report, findingRule f == rid]
    else expectationFailure (unwords ["Missing resource", path])

projectFindings :: RuleId -> FilePath -> IO [Finding]
projectFindings rid dir = do
  exists <- doesDirectoryExist dir
  if exists
    then do
      report <- runCheck SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
      runReportFailures report `shouldBe` []
      pure [f | f <- runReportFindings report, findingRule f == rid]
    else expectationFailure (unwords ["Missing resource", dir])

-- | The property that keeps the split honest: running a project rule through
-- fact files on disk must find exactly what running it in one process finds.
--
-- This is what catches the whole class of bug the split introduces, where a
-- project rule reads a fact that is sitting in memory in the all-in-one path
-- and that extraction never serialises. It runs per project rule rather than
-- over a list of projects, so a rule added later is covered without anyone
-- remembering to add it anywhere.
splitAgrees :: FilePath -> IO ()
splitAgrees dir = withSystemTempDirectory "hopinion-split" $ \tmp -> do
  let root = SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
  inOneProcess <- runCheck root
  eModels <- discoverPackages root dir
  case eModels of
    Left err -> expectationFailure (T.unpack err)
    Right models -> do
      names <- mapM (writeFacts tmp root) models
      throughFiles <- runProjectCommand [tmp </> T.unpack n ++ ".json" | n <- names] names
      runReportFailures throughFiles `shouldBe` []
      projectLevelFindings throughFiles `shouldBe` projectLevelFindings inOneProcess

projectLevelFindings :: RunReport -> [Finding]
projectLevelFindings report =
  sortOn
    (\f -> (findingSpan f, ruleIdText (findingRule f), findingMessage f))
    [ f
    | f <- runReportFindings report,
      ruleLevel (ruleFor (findingRule f)) == LevelProject
    ]

writeFacts :: FilePath -> SourceRoot -> PackageModel -> IO T.Text
writeFacts tmp root pm = do
  facts <- buildPackageFacts root pm
  let name = packageNameText (packageModelName pm)
  LB.writeFile (tmp </> T.unpack name ++ ".json") (encodeFacts facts)
  pure name
