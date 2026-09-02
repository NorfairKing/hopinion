{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | One spec for every rule, so that adding a rule adds resources and no test
-- code, and one test for every resource, so that adding a case adds a file and
-- no test code either. It also carries the meta-properties, which therefore
-- cost nothing per rule.
module Hopinion.RuleSpec (spec) where

import Data.List (sort)
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run
import Path (Dir, File, Path, Rel, addExtension, fileExtension, parseRelDir, reldir, toFilePath, (</>))
import Path.IO (listDirRel)
import Test.Syd
import Text.Colour (TerminalCapabilities (..), renderChunksText)

resourceDir :: Path Rel Dir
resourceDir = [reldir|test_resources/Rule|]

spec :: Spec
spec = do
  -- Two rules by one name, or a name that is not an id, is a value that fails
  -- to be a set, and this is where the rules that ship are held to being one.
  it "ships a set of rules" $
    case ruleSet builtinRules [] of
      Left err -> expectationFailure (T.unpack (renderChunksText WithoutColours (renderRuleSetError err)))
      Right _ -> pure ()

  -- And this is what stops the rest of the suite passing over no rules when they
  -- are not: shippedRules falls back to the empty set, which every spec below
  -- would otherwise read as a rule that found nothing.
  it "runs the specs below over exactly the rules that ship" $
    map ruleId (ruleSetRules shippedRules) `shouldBe` map ruleId builtinRules

  -- Both directions at once: a rule with no resources fails here, and so does a
  -- directory left behind by a renamed or deleted rule.
  it "has a directory of resources for each rule and no others" $ do
    (dirs, files) <- listDirRel resourceDir
    expected <- traverse (parseRelDir . T.unpack . ruleIdText . ruleId) builtinRules
    sort dirs `shouldBe` sort expected
    files `shouldBe` []

  -- An id is what a suppression will name, so it has to survive being written
  -- down and read back.
  it "has ids that survive being written down and read back" $
    mapM_ (\r -> parseRuleId (ruleIdText (ruleId r)) `shouldBe` Just (ruleId r)) builtinRules

  mapM_ ruleSpec builtinRules

ruleSpec :: Rule -> Spec
ruleSpec r = describe (T.unpack (ruleIdText (ruleId r))) $ do
  dir <- runIO ((resourceDir </>) <$> parseRelDir (T.unpack (ruleIdText (ruleId r))))
  (_, entries) <- runIO (listDirRel dir)
  let modules = sort [e | e <- entries, fileExtension e == Just ".hs"]

  -- A rule with only clean resources would pass while never firing, and a rule
  -- with only dirty ones would pass while firing on everything, so both have to
  -- be there.
  it "has both a case it reports on and a case it stays quiet about" $
    modules `shouldSatisfy` \ms -> length ms >= 2

  mapM_ (moduleCase r dir) modules

-- | One module, and beside it the golden of what the rule makes of it.
--
-- The golden rather than only its emptiness, because "reports something" is
-- satisfied by a rule that reports the wrong line, about the wrong declaration,
-- with the wrong sentence in it.
moduleCase :: Rule -> Path Rel Dir -> Path Rel File -> Spec
moduleCase r dir file = describe (toFilePath file) $ do
  let moduleFile = dir </> file
  golden <- runIO (addExtension ".golden" moduleFile)
  it "reports what the golden says" $
    goldenTextFile (toFilePath golden) $ do
      ctx <- factsForFile shippedRules moduleFile [] ComponentLib
      pure (renderFindings (findingsOf r ctx))

findingsOf :: Rule -> ModuleContext -> [Finding]
findingsOf r ctx = checkResultFindings (moduleCheckFindings (ruleCheck r) ctx)

-- | Every finding as one line: which rule, where, what it is about, and what it
-- says. Sorted, because the order findings arrive in is the order a rule
-- happened to produce them.
renderFindings :: [Finding] -> T.Text
renderFindings fs =
  T.unlines
    ( sort
        [ T.intercalate
            "\t"
            [ ruleIdText (findingRule f),
              spanText (findingSpan f),
              scopeText (findingScope f),
              findingMessage f
            ]
        | f <- fs
        ]
    )
  where
    scopeText sk = case sk of
      ScopeOfFile m -> moduleRefText m
      ScopeOfDecl m d -> T.concat [moduleRefText m, " ", declNameText d]
