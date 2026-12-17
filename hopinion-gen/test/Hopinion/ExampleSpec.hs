{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The two example repositories the Nix end to end tests drive through the
-- derivations, checked here first.
--
-- Everything nix/e2e.nix asserts about these projects rests on properties of
-- the projects themselves: which packages they hold, which layer each finding
-- comes from, and which file the path check greps for. Those properties are
-- cheap to check here and expensive to check there, so they are checked here,
-- and a change to an example fails in seconds rather than after a Nix build.
module Hopinion.ExampleSpec (spec) where

import Data.List (nub, sort)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Choices (choicesFile, readChoicesFrom, renderChoicesFileError, unChoices)
import Hopinion.Facts.Name
import Hopinion.Facts.Place (wholeFileSpan)
import Hopinion.Project
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule
import Hopinion.Rule.Gen (exampleRepositoryRule, shippedRules)
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run (runRepositoryCommand)
import Hopinion.TestUtils (checkBuilt, packagesIn)
import Path (Dir, Path, Rel, reldir, relfile, toFilePath, (</>))
import Path.IO (listDirRel, makeAbsolute)
import Test.Syd
import Text.Colour (TerminalCapabilities (..), renderChunksText)

spec :: Spec
spec = do
  let resourceDir :: Path Rel Dir
      resourceDir = [reldir|test_resources/Example|]

  -- A source root over a directory, resolved against the working directory the
  -- suite runs in, which is the package directory.
  let rootAt :: Path Rel Dir -> IO SourceRoot
      rootAt dir = do
        absDir <- makeAbsolute dir
        pure
          SourceRoot
            { sourceRootDir = absDir,
              sourceRootPrefix = Nothing
            }

  let renderedReportFor :: Path Rel Dir -> IO Text
      renderedReportFor dir = do
        root <- rootAt dir
        report <- checkBuilt shippedRules root
        (sources, missing) <- sourcesForReport [root] report
        pure (renderReportColoured shippedRules sources (report <> missing))

  it "has the three examples nix/e2e.nix names, and the golden of the dirty one" $ do
    (dirs, files) <- listDirRel resourceDir
    sort dirs `shouldBe` [[reldir|clean|], [reldir|decided|], [reldir|dirty|]]
    sort files `shouldBe` [[relfile|dirty.golden|]]

  -- A repository decides which rules it is held to in one file at its root,
  -- which the check builders hand each derivation. This is that path bar the
  -- builders and the command line: the file is read, the rule it names stops
  -- running, and the finding it would have made is gone.
  describe "decided" $ do
    it "does not run the rule its hopinion.yaml decided against" $ do
      root <- rootAt (resourceDir </> [reldir|decided|])
      decided <- readChoicesFrom (sourceRootDir root </> choicesFile)
      rs <- case decided of
        Left err -> expectationFailure (T.unpack (renderChoicesFileError err))
        Right choices -> case withoutRules (unChoices choices) shippedRules of
          Left err -> expectationFailure (T.unpack (renderChunksText WithoutColours (renderRuleSetError err)))
          Right rs -> pure rs
      report <- checkBuilt rs root
      report `shouldBe` mempty

    -- The same repository with nothing decided, so that the test above is known
    -- to be about the file rather than about a repository with nothing wrong in
    -- it. Read from the same tree with the file left out of the picture, which
    -- is what a rule set that never had the repository's say applied is.
    it "would report it, so the file is what made the difference" $ do
      root <- rootAt (resourceDir </> [reldir|decided|])
      report <- checkBuilt shippedRules root
      map findingRule (complaintsFindings report)
        `shouldBe` [RuleId "CommentBareTodo"]

  describe "clean" $ do
    it "passes every check, which is what the Nix builders assert of it" $ do
      report <- checkBuilt shippedRules =<< rootAt (resourceDir </> [reldir|clean|])
      report `shouldBe` mempty

    -- The builders run the rules about the repository's files over it too.
    it "passes the rules about the repository's files" $ do
      report <- runRepositoryCommand shippedRules =<< makeAbsolute (resourceDir </> [reldir|clean|])
      report `shouldBe` mempty

    it "has nothing for the example repository rule to report" $ do
      -- The example executable's rule beside the rules that ship, which is the
      -- set the end to end checks run it with.
      rs <-
        either
          (expectationFailure . T.unpack . renderChunksText WithoutColours . renderRuleSetError)
          pure
          (ruleSet (builtinRules ++ [exampleRepositoryRule]) [])
      report <- runRepositoryCommand rs =<< makeAbsolute (resourceDir </> [reldir|clean|])
      [f | f <- complaintsRepositoryFindings report, repositoryFindingRule f == ruleId exampleRepositoryRule]
        `shouldBe` []

  describe "dirty" $ do
    -- The Nix check compares eval-time discovery against this same list, so it
    -- is stated here too rather than only there.
    it "holds the three packages the Nix checks name" $ do
      models <- packagesIn =<< rootAt (resourceDir </> [reldir|dirty|])
      map packageModelName models
        `shouldBe` [PackageName "lonely", PackageName "thing", PackageName "thing-gen"]

    -- Each builder needs something to fail on, and they fail at different
    -- levels, so an example that lost a level would leave one of them green
    -- whatever the tool did.
    it "fails at every level" $ do
      report <- checkBuilt shippedRules =<< rootAt (resourceDir </> [reldir|dirty|])
      [t | ComplaintFailure t <- unComplaints report] `shouldBe` []
      sort (nub (map ruleLevel (mapMaybe (ruleFor shippedRules . findingRule) (complaintsFindings report))))
        `shouldBe` [LevelModule, LevelPackage, LevelProject]

    -- What the end to end check of a rule added about the repository's files
    -- rests on: the README is what that rule reports, and nothing else is.
    it "has a README for the example repository rule to report" $ do
      -- The example executable's rule beside the rules that ship, which is the
      -- set the end to end checks run it with.
      rs <-
        either
          (expectationFailure . T.unpack . renderChunksText WithoutColours . renderRuleSetError)
          pure
          (ruleSet (builtinRules ++ [exampleRepositoryRule]) [])
      report <- runRepositoryCommand rs =<< makeAbsolute (resourceDir </> [reldir|dirty|])
      [f | f <- complaintsRepositoryFindings report, repositoryFindingRule f == ruleId exampleRepositoryRule]
        `shouldBe` [ RepositoryFinding
                       { repositoryFindingRule = RuleId "ExampleNoShoutingReadme",
                         repositoryFindingSpan = wholeFileSpan [relfile|README|],
                         repositoryFindingMessage = "A README in capitals."
                       }
                   ]

    -- What the end to end checks of the shipped rules about the repository's
    -- files rest on: the example has no .hlint.yaml, and that is all they find.
    it "has no .hlint.yaml, and nothing else for the rules about the repository's files to report" $ do
      report <- runRepositoryCommand shippedRules =<< makeAbsolute (resourceDir </> [reldir|dirty|])
      report
        `shouldBe` complaintsOf
          [ ComplaintRepositoryFinding
              RepositoryFinding
                { repositoryFindingRule = RuleId "HsUseHlint",
                  repositoryFindingSpan = wholeFileSpan [relfile|.hlint.yaml|],
                  repositoryFindingMessage = "There is no .hlint.yaml at the repository root."
                }
          ]

    -- The golden is where the file name the Nix path check greps for is
    -- visible, so a rename of it here shows up as a change to this file.
    it "reports what the Nix checks read back" $
      goldenTextFile
        (toFilePath (resourceDir </> [relfile|dirty.golden|]))
        (renderedReportFor (resourceDir </> [reldir|dirty|]))
