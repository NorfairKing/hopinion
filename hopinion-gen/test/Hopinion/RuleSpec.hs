{-# LANGUAGE OverloadedStrings #-}

-- | One spec for every rule, so that adding a rule adds fixtures and no test
-- code. It also carries the meta-properties, which therefore cost nothing per
-- rule either.
module Hopinion.RuleSpec (spec) where

import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry
import Hopinion.Run
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import Test.Syd

spec :: Spec
spec = mapM_ ruleSpec allRuleIds

-- | A rule id contains a path separator and a directory name must not, so the
-- fixture directory spells it with a tilde.
fixtureDirFor :: RuleId -> FilePath
fixtureDirFor rid = "test/fixtures" </> map slashToTilde (T.unpack (ruleIdText rid))
  where
    slashToTilde c = if c == '/' then '~' else c

ruleSpec :: RuleId -> Spec
ruleSpec rid =
  describe (T.unpack (ruleIdText rid)) $ do
    let dir = fixtureDirFor rid
    it "has a fixture directory" $ do
      exists <- doesDirectoryExist dir
      exists `shouldBe` True
    case ruleLevel (ruleFor rid) of
      LevelModule -> do
        it "finds nothing in its good module" $ do
          fs <- moduleFindings rid (dir </> "good.hs")
          fs `shouldBe` []
        it "finds something in its bad module" $ do
          fs <- moduleFindings rid (dir </> "bad.hs")
          fs `shouldNotBe` []
      _ -> do
        it "finds nothing in its good project" $ do
          fs <- projectFindings rid (dir </> "good")
          fs `shouldBe` []
        it "finds something in its bad project" $ do
          fs <- projectFindings rid (dir </> "bad")
          fs `shouldNotBe` []

moduleFindings :: RuleId -> FilePath -> IO [Finding]
moduleFindings rid path = do
  exists <- doesFileExist path
  if exists
    then do
      report <- runModuleCommand path [] ComponentLib
      pure [f | f <- runReportFindings report, findingRule f == rid]
    else expectationFailure (unwords ["Missing fixture", path])

projectFindings :: RuleId -> FilePath -> IO [Finding]
projectFindings rid dir = do
  exists <- doesDirectoryExist dir
  if exists
    then do
      report <- runCheck SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}
      runReportFailures report `shouldBe` []
      pure [f | f <- runReportFindings report, findingRule f == rid]
    else expectationFailure (unwords ["Missing fixture", dir])
