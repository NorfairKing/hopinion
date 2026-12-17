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
import qualified Data.Text.IO as TIO
import Hopinion.Annotation (OverBroad, Unused)
import Hopinion.Compiled (MissingArtifacts)
import Hopinion.Facts.Gen ()
import Hopinion.Facts.Name (ComponentName (..), ModuleKey (..), PackageName (..))
import Hopinion.Facts.Place (ModuleRef (..), Position (..), ScopeKey (..), Span (..), wholeFileSpan)
import Hopinion.Facts.Suppression (nonEmptyText)
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule (Finding (..), RepositoryCheck (..), RepositoryFinding (..), Rule (..), RuleImpl (..), renderRuleSetError, ruleSet)
import Hopinion.Rule.Gen (exampleRepositoryRule, shippedRules)
import Hopinion.Rule.Id (RuleId (..))
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run (runRepositoryCommand)
import Hopinion.TestUtils (checkBuilt)
import Path (Dir, Path, Rel, reldir, relfile, toFilePath, (</>))
import Path.IO (ensureDir, listDirRel, makeAbsolute, withSystemTempDir)
import System.Posix.Files (createSymbolicLink)
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Aeson
import Text.Colour (TerminalCapabilities (..), renderChunksText)

spec :: Spec
spec = do
  let resourceDir :: Path Rel Dir
      resourceDir = [reldir|test_resources/Report|]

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

  -- A report crosses a process boundary the same way facts do, so it is held to
  -- the same standard.
  describe "Finding" $ do
    genValidSpec @Finding
    jsonSpec @Finding
  describe "RepositoryFinding" $ do
    genValidSpec @RepositoryFinding
    jsonSpec @RepositoryFinding
  describe "Unused" $ do
    genValidSpec @Unused
    jsonSpec @Unused
  describe "OverBroad" $ do
    genValidSpec @OverBroad
    jsonSpec @OverBroad
  describe "ParseFailure" $ do
    genValidSpec @ParseFailure
    jsonSpec @ParseFailure
  describe "StoreProblem" $ do
    genValidSpec @StoreProblem
    jsonSpec @StoreProblem
  describe "MissingArtifacts" $ do
    genValidSpec @MissingArtifacts
    jsonSpec @MissingArtifacts
  describe "Failure" $ do
    genValidSpec @Failure
    jsonSpec @Failure
  describe "Complaint" $ do
    genValidSpec @Complaint
    jsonSpec @Complaint
  describe "Complaints" $ do
    genValidSpec @Complaints
    jsonSpec @Complaints
    it "round trips through the bytes a report directory holds" $
      forAllValid $ \complaints ->
        decodeReport (encodeReport complaints) `shouldBe` Right complaints
    -- The one question a wrapper deciding whether to fail has to ask.
    it "is clean exactly when it has nothing to complain about" $
      forAllValid $ \complaints ->
        isClean complaints `shouldBe` null (unComplaints complaints)

  it "has the repository the goldens are of, and the goldens" $ do
    (dirs, files) <- listDirRel resourceDir
    sort dirs `shouldBe` [[reldir|repo|]]
    sort files `shouldBe` [[relfile|every-kind.golden|], [relfile|failure.golden|], [relfile|own-fix.golden|], [relfile|repository-file.golden|], [relfile|repository-link-outside.golden|], [relfile|repository-unknown-rule.golden|]]

  it "shows a finding, a broken suppression, an unused one and an over-broad one" $
    goldenTextFile (toFilePath (resourceDir </> [relfile|every-kind.golden|])) $ do
      root <- rootAt (resourceDir </> [reldir|repo|])
      report <- checkBuilt shippedRules root
      (sources, missing) <- sourcesForReport [root] report
      pure (renderReportColoured shippedRules sources (report <> missing))

  -- The goldens are the coloured rendering, so the plain one is the direction
  -- nothing else covers: without this, 'printReport' could hand a pipe the
  -- escape sequences and every golden would still match.
  it "colours the report for a terminal and not for a pipe" $ do
    root <- rootAt (resourceDir </> [reldir|repo|])
    complaints <- checkBuilt shippedRules root
    (sources, missing) <- sourcesForReport [root] complaints
    let together = complaints <> missing
    renderReportColoured shippedRules sources together `shouldSatisfy` T.isInfixOf "\ESC"
    renderReport shippedRules sources together `shouldSatisfy` not . T.isInfixOf "\ESC"

  -- A finding shows what to do instead and not why, so the report says once
  -- where the why is.
  -- Once rather than per finding, because it is the same sentence each time.
  it "says once how to see why a rule exists" $ do
    root <- rootAt (resourceDir </> [reldir|repo|])
    complaints <- checkBuilt shippedRules root
    (sources, missing) <- sourcesForReport [root] complaints
    T.count "to see why the rule exists" (renderReport shippedRules sources (complaints <> missing))
      `shouldBe` 1

  -- A failure is what the tool could not do rather than what is wrong with the
  -- code, so it has no position and nothing to show underneath.
  it "shows a failure with no code under it" $
    pureGoldenTextFile (toFilePath (resourceDir </> [relfile|failure.golden|])) $
      renderReportColoured
        shippedRules
        (SourceMap M.empty)
        (failureComplaints [FailureFactsIncomplete (StoreProblemNoFactsForPackage (PackageName "lonely"))])

  -- A finding about one of the repository's files is shown against that file
  -- when it is there, and with no code under it when it is not, which is what
  -- a rule asking for a file can be reporting. Either way it is offered the way
  -- out a repository has, since no suppression reaches it.
  it "shows a finding about a file of the repository, there or not, without a suppression to write" $
    goldenTextFile (toFilePath (resourceDir </> [relfile|repository-file.golden|])) $ do
      rs <-
        either
          (expectationFailure . T.unpack . renderChunksText WithoutColours . renderRuleSetError)
          pure
          (ruleSet (builtinRules ++ [exampleRepositoryRule]) [])
      pure $
        renderReportColoured
          rs
          (SourceMap (M.singleton [relfile|README|] "THIS README IS SHOUTING.\n"))
          ( complaintsOf
              [ ComplaintRepositoryFinding
                  RepositoryFinding
                    { repositoryFindingRule = RuleId "ExampleNoShoutingReadme",
                      repositoryFindingSpan = wholeFileSpan [relfile|README|],
                      repositoryFindingMessage = "A README in capitals."
                    },
                ComplaintRepositoryFinding
                  RepositoryFinding
                    { repositoryFindingRule = RuleId "ExampleNoShoutingReadme",
                      repositoryFindingSpan = wholeFileSpan [relfile|docs/README|],
                      repositoryFindingMessage = "A README that is not there."
                    }
              ]
          )

  -- The report reads a file the way the rule does, so a README that is a link
  -- out of the repository is not there to show, whatever is at the other end.
  it "shows nothing of a file a link outside the repository points at" $
    goldenTextFile (toFilePath (resourceDir </> [relfile|repository-link-outside.golden|])) $
      withSystemTempDir "hopinion-report" $ \tmp -> do
        ensureDir (tmp </> [reldir|repo|])
        TIO.writeFile (toFilePath (tmp </> [relfile|outside|])) "OUTSIDE CONTENT\n"
        -- Written as text, because a path cannot hold a parent directory.
        createSymbolicLink "../outside" (toFilePath (tmp </> [relfile|repo/README|]))
        let reportsReadme =
              Rule
                { ruleId = RuleId "ReportsReadme",
                  ruleText = "Reports the README.",
                  ruleWhy = "So that a report about it can be drawn.",
                  ruleFix = "Nothing to do.",
                  ruleImpl =
                    RuleImplRepository
                      ( RepositoryCheck
                          ( \_ ->
                              pure
                                [ RepositoryFinding
                                    { repositoryFindingRule = RuleId "ReportsReadme",
                                      repositoryFindingSpan = wholeFileSpan [relfile|README|],
                                      repositoryFindingMessage = "The README."
                                    }
                                ]
                          )
                      )
                }
        rs <-
          either
            (expectationFailure . T.unpack . renderChunksText WithoutColours . renderRuleSetError)
            pure
            (ruleSet [reportsReadme] [])
        report <- runRepositoryCommand rs (tmp </> [reldir|repo|])
        (sources, missing) <- sourcesForRepositoryReport (tmp </> [reldir|repo|]) report
        pure (renderReport rs sources (report <> missing))

  -- A rule that knows which of its fix's cases a finding is says that case
  -- alone, and one that does not says its whole fix.
  it "shows a finding's own fix instead of its rule's, and its rule's when it has none" $
    pureGoldenTextFile (toFilePath (resourceDir </> [relfile|own-fix.golden|])) $
      renderReport
        shippedRules
        (SourceMap (M.singleton [relfile|src/Thing.hs|] "-- TODO one\n-- TODO two\n"))
        ( complaintsOf
            [ ComplaintFinding
                Finding
                  { findingRule = RuleId "CommentBareTodo",
                    findingScope =
                      ScopeKeyOfFile
                        ModuleRef
                          { moduleRefComponent = ComponentName "lib",
                            moduleRefModule = ModuleKey "Thing"
                          },
                    findingSpan =
                      Span
                        { spanFile = [relfile|src/Thing.hs|],
                          spanStart =
                            Position
                              { positionLine = 1,
                                positionCol = 1
                              },
                          spanEnd =
                            Position
                              { positionLine = 1,
                                positionCol = 7
                              }
                        },
                    findingMessage = "A TODO with no issue reference or URL.",
                    findingFix = nonEmptyText "Make this one say which issue it waits for."
                  },
              ComplaintFinding
                Finding
                  { findingRule = RuleId "CommentBareTodo",
                    findingScope =
                      ScopeKeyOfFile
                        ModuleRef
                          { moduleRefComponent = ComponentName "lib",
                            moduleRefModule = ModuleKey "Thing"
                          },
                    findingSpan =
                      Span
                        { spanFile = [relfile|src/Thing.hs|],
                          spanStart =
                            Position
                              { positionLine = 2,
                                positionCol = 1
                              },
                          spanEnd =
                            Position
                              { positionLine = 2,
                                positionCol = 7
                              }
                        },
                    findingMessage = "A TODO with no issue reference or URL.",
                    findingFix = Nothing
                  }
            ]
        )

  -- A report from another rule set names a rule this one does not have, so
  -- turning that rule off here would refuse to run rather than help.
  it "offers no way to turn off a rule about the repository's files that this run does not have" $
    pureGoldenTextFile (toFilePath (resourceDir </> [relfile|repository-unknown-rule.golden|])) $
      renderReport
        shippedRules
        (SourceMap M.empty)
        ( complaintsOf
            [ ComplaintRepositoryFinding
                RepositoryFinding
                  { repositoryFindingRule = RuleId "NoSuchRule",
                    repositoryFindingSpan = wholeFileSpan [relfile|README|],
                    repositoryFindingMessage = "Something about the README."
                  }
            ]
        )
