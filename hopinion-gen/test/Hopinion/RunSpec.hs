{-# LANGUAGE OverloadedStrings #-}

module Hopinion.RunSpec (spec) where

import Data.List (sort)
import qualified Data.Text as T
import Hopinion.Rule (withoutRules)
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Rule.Id
import Hopinion.Run
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Syd

resourceDir :: FilePath
resourceDir = "test_resources/Run"

spec :: Spec
spec = describe "explainRule" $ do
  -- The two a reader is shown prose for. The third thing a name can turn out to
  -- be is a name nothing answers to, whose whole text this module owns and is
  -- asserted exactly below.
  it "has a golden for each rule an explanation can be about" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` ["runs.golden", "turned-off.golden"]

  -- What a reader is shown is external output, so it is goldened rather than
  -- restated here out of the same fields the code assembles it from.
  it "explains a rule this run makes" $
    goldenTextFile (resourceDir </> "runs.golden") $
      pure $ case explainRule shippedRules (RuleId "HsNoCustomShowRead") of
        Explained t -> t
        NoRuleCalled t -> t

  -- A rule the repository turned off is still a rule this build has, so saying
  -- there is no such rule would send a reader looking for a typo they did not
  -- make.
  it "explains a rule this repository has turned off, and says it is off" $
    goldenTextFile (resourceDir </> "turned-off.golden") $
      case withoutRules [RuleId "HsNoCustomShowRead"] shippedRules of
        Left err -> fail (T.unpack err)
        Right rs ->
          pure $ case explainRule rs (RuleId "HsNoCustomShowRead") of
            Explained t -> t
            NoRuleCalled t -> t

  -- A name nothing answers to is a question this build cannot answer, so it is
  -- refused rather than answered with prose that reads like an explanation.
  it "refuses a name nothing answers to" $
    explainRule shippedRules (RuleId "NoSuchRule")
      `shouldBe` NoRuleCalled
        "There is no rule called NoSuchRule in this build of hopinion.\n\
        \Run list-rules to see the ones there are.\n"
