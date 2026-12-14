{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | One spec for every rule, so that adding a rule adds resources and no test
-- code, and one test for every resource, so that adding a case adds a file and
-- no test code either. It also carries the meta-properties, which therefore
-- cost nothing per rule.
module Hopinion.RuleSpec (spec) where

import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist.Sql (Migration, Single (..), rawSql)
import Hopinion.Facts.Gen ()
import Hopinion.Rule
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Store (withMemoryStore)
import Hopinion.TestUtils (ruleResourcesDir, ruleSpec)
import Path (parseRelDir)
import Path.IO (listDirRel)
import Test.Syd
import Test.Syd.Validity
import Text.Colour (TerminalCapabilities (..), renderChunksText)

spec :: Spec
spec = do
  describe "CheckResult" $ do
    genValidSpec @CheckResult
    monoidSpec @CheckResult

  -- Two rules by one name, or a name that is not an id, is a value that fails
  -- to be a set, and this is where the rules that ship are held to being one.
  it "ships a set of rules" $
    case ruleSet builtinRules [] of
      Right _ -> pure ()
      Left err -> expectationFailure (T.unpack (renderChunksText WithoutColours (renderRuleSetError err)))

  -- And this is what stops the rest of the suite passing over no rules when they
  -- are not: shippedRules falls back to the empty set, which every spec below
  -- would otherwise read as a rule that found nothing.
  it "runs the specs below over exactly the rules that ship" $
    map ruleId (ruleSetRules shippedRules) `shouldBe` map ruleId builtinRules

  -- Both directions at once: a rule with no resources fails here, and so does a
  -- directory left behind by a renamed or deleted rule.
  it "has one resource directory per rule and no others" $ do
    (dirs, files) <- listDirRel ruleResourcesDir
    expected <-
      traverse
        (parseRelDir . T.unpack . unRuleId . ruleId)
        (ruleSetRules shippedRules)
    sort dirs `shouldBe` sort expected
    files `shouldBe` []

  -- An id is what a suppression names, so it has to survive being written down
  -- and read back. Both directions, since a rule whose text no longer parses
  -- would take every suppression naming it with it.
  it "reads every rule id back from the text it is written as" $
    traverse (parseRuleId . unRuleId . ruleId) (ruleSetRules shippedRules)
      `shouldBe` Just (map ruleId (ruleSetRules shippedRules))

  -- A reader meets the rule text beside the code it is about, where there is
  -- room for a line. The bound is the column this repository wraps prose at,
  -- and a rule that wants more than it is one saying two things: the second
  -- belongs in the why or the fix.
  it "says what every rule asks for in one line" $
    [(ruleId r, T.length (ruleText r)) | r <- ruleSetRules shippedRules, T.length (ruleText r) > 80]
      `shouldBe` []

  -- The fix is the only guidance a finding gives, so a rule without one leaves
  -- a reader with nothing to do but suppress.
  it "says what to do instead for every rule" $
    [ruleId r | r <- ruleSetRules shippedRules, T.null (T.strip (ruleFix r))]
      `shouldBe` []

  -- A rule's facts are its own, so two rules declaring a table by one name
  -- would be two rules writing into and reading from each other's rows.
  it "keeps every rule's facts in tables no other rule declares" $ do
    let tablesIn :: [Migration] -> IO [Text]
        tablesIn migrations =
          map unSingle
            <$> withMemoryStore
              migrations
              (rawSql "SELECT name FROM sqlite_master WHERE type = 'table'" [])
    envelope <- tablesIn []
    perRule <-
      traverse
        (\r -> filter (`notElem` envelope) <$> tablesIn (ruleMigrations [r]))
        (ruleSetRules shippedRules)
    let declared = concat perRule
    [t | t <- nub declared, length (filter (== t) declared) > 1] `shouldBe` []

  mapM_ ruleSpec (ruleSetRules shippedRules)
