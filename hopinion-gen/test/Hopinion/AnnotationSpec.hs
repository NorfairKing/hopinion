{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.AnnotationSpec (spec) where

import Control.Monad (forM)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Annotation
import Hopinion.Comment
import Hopinion.Facts
import Hopinion.Project
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run
import Path (mkRelFile, toFilePath)
import Path.IO (resolveDir')
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

-- | One miniature repository per thing a suppression can be doing: answering
-- for a finding, no longer relevant, or written somewhere it cannot attach.
-- Each one beside the golden of what the tool makes of it.
resourceDir :: FilePath
resourceDir = "test_resources/Annotation"

spec :: Spec
spec = do
  it "has a project for each of the three states a suppression can be in" $ do
    entries <- listDirectory resourceDir
    sort entries
      `shouldBe` [ "misplaced",
                   "misplaced.golden",
                   "self-weeding",
                   "self-weeding.golden",
                   "suppressed"
                 ]

  describe "parseAnnotation" $ do
    it "rejects a bare marker with no rule" $
      parsed "[allow] because"
        `shouldBe` Left "A bare [allow] would silently absorb rules added later. Name the rule."
    it "rejects an unknown rule" $
      parsed "[allow:NoSuchRule] because"
        `shouldBe` Left "Unknown rule id: NoSuchRule"
    it "rejects a suppression with no reason" $
      parsed "[allow:CommentBareTodo]"
        `shouldBe` Left "A suppression with no reason is a config exception with extra steps."
    it "rejects a comma list of rules" $
      parsed "[allow:CommentBareTodo,HsGenValidInGenPackage] because"
        `shouldBe` Left "One rule per annotation: two rules at one site means two reasons."
    it "refuses to sit in a documentation comment" $
      parsedIn StyleHaddockNext "[allow:CommentBareTodo] because"
        `shouldBe` Left "A suppression has no business in generated documentation."
    it "refuses to be unattached" $
      parsedWith Unattached StyleLine "[allow:CommentBareTodo] because"
        `shouldBe` Left "This suppression is not attached to anything. Move it against the code it concerns."
    it "accepts a rule and a reason" $ do
      reason <- givenReason "because it is fine"
      parsed "[allow:CommentBareTodo] because it is fine"
        `shouldBe` Right
          AnnotationFact
            { annotationFactRule = RuleId "CommentBareTodo",
              annotationFactScope = ScopeOfDecl exampleModule (DeclName "loose"),
              annotationFactPrecision = PrecisionDecl,
              annotationFactReason = ReasonGiven reason,
              annotationFactSpan = spanAt 1
            }
    it "records the adoption reason as its own case" $
      parsed (T.concat ["[allow:CommentBareTodo] ", adoptionReasonText])
        `shouldBe` Right
          AnnotationFact
            { annotationFactRule = RuleId "CommentBareTodo",
              annotationFactScope = ScopeOfDecl exampleModule (DeclName "loose"),
              annotationFactPrecision = PrecisionDecl,
              annotationFactReason = ReasonAdoption,
              annotationFactSpan = spanAt 1
            }

  -- The text the report offers a reader comes from here, so a suppression this
  -- suggests and 'parseAnnotation' then rejects would be worse than no
  -- suggestion at all. The rejection is real and is the case above: a
  -- site-scoped comment that attaches to nothing is refused.
  --
  -- Which form is needed turns on two independent things, so there is a case
  -- for each. A comment above a module header has a real span and a file scope.
  -- A generated instance has a declaration scope and no line to point at.
  describe "suppressionFor" $ do
    it "is site-scoped for a finding about code" $
      suppressionFor todoFinding {findingSpan = spanAt 7} "because"
        `shouldBe` "-- [allow:CommentBareTodo] because"
    it "is file-scoped for a finding about a whole file" $
      suppressionFor todoFinding {findingSpan = wholeFileSpan exampleFile} "because"
        `shouldBe` "-- [allow:file:CommentBareTodo] because"
    it "is file-scoped for a finding whose comment attaches to no declaration" $
      suppressionFor todoFinding {findingScope = ScopeOfFile exampleModule} "because"
        `shouldBe` "-- [allow:file:CommentBareTodo] because"

  describe "applySuppression" $ do
    it "leaves an unannotated finding alone" $
      applySuppression [] [todoFinding]
        `shouldBe` Suppression
          { suppressionRemaining = [todoFinding],
            suppressionUnused = [],
            suppressionOverBroad = []
          }
    it "reports an annotation that suppresses nothing" $
      withParsed "[allow:CommentBareTodo] because" $ \a ->
        applySuppression [a] []
          `shouldBe` Suppression
            { suppressionRemaining = [],
              suppressionUnused = [a],
              suppressionOverBroad = []
            }
    it "reports an annotation that suppresses more than one finding" $
      withParsed "[allow:CommentBareTodo] because" $ \a ->
        applySuppression [a] [todoFinding, todoFinding]
          `shouldBe` Suppression
            { suppressionRemaining = [],
              suppressionUnused = [],
              suppressionOverBroad = [OverBroad {overBroadAnnotation = a, overBroadCount = 2}]
            }

  -- Written suppressions, read back and matched against the findings they
  -- answer for. Between them the modules cover both forms: the site-scoped one
  -- against a declaration, and the file-scoped one for the two placements where
  -- a comment attaches to no declaration and a site-scoped suppression would be
  -- refused. That second half is what the report offers for such a finding, so
  -- this is where the offer is held to working.
  describe "suppressed" $
    it "is clean, because every finding in it is suppressed" $ do
      report <- runCheck shippedRules noHieDirectories =<< rootAt (resourceDir </> "suppressed")
      runReportComplaints report `shouldBe` mempty

  -- The package runs and the project run are separate processes, so they can be
  -- given different rule sets. A suppression naming a rule the project run does
  -- not run belongs to no level: it answers for nothing and is reported unused
  -- by nobody, which is the silent accumulation the whole mechanism exists to
  -- stop, arriving by the one door that does not go past the parser.
  describe "a rule set that changed between the two halves of a run" $
    it "reports a suppression in the facts naming a rule the project run has turned off" $
      withSystemTempDirectory "hopinion-turned-off" $ \tmp -> do
        root <- rootAt (resourceDir </> "suppressed")
        withEverything <- either (expectationFailure . T.unpack) pure (ruleSet builtinRules [])
        withoutTodo <-
          either
            (expectationFailure . T.unpack)
            pure
            (ruleSet builtinRules [RuleId "CommentBareTodo"])
        eModels <- discoverPackages root (sourceRootDir root)
        case eModels of
          Left err -> expectationFailure (T.unpack err)
          Right models -> do
            names <- forM models $ \pm -> do
              let name = packageNameText (packageModelName pm)
              let dir = tmp </> T.unpack name
              createDirectoryIfMissing True dir
              absDir <- resolveDir' (toFilePath (packageModelDir pm))
              report <- runPackageCommand withEverything noHieDirectories root absDir (Just dir)
              (sources, _) <- sourcesForReport [root] report
              writeReportTo withEverything dir sources report
              pure name
            report <-
              runProjectCommand
                withoutTodo
                noHieDirectories
                [tmp </> T.unpack n | n <- names]
                names
                Nothing
            complaintsFailures (runReportComplaints report)
              `shouldBe` [ "A suppression in the facts names CommentBareTodo, which this run does not \
                           \run. The package outputs and this run were given different rule sets.",
                           "A suppression in the facts names CommentBareTodo, which this run does not \
                           \run. The package outputs and this run were given different rule sets.",
                           "A suppression in the facts names CommentBareTodo, which this run does not \
                           \run. The package outputs and this run were given different rule sets."
                         ]

  -- The keystone. On-by-default with unlimited local escapes is only safe while
  -- a suppression cannot outlive its reason, so every way one can stop being
  -- relevant has to fail the run rather than sit there.
  --
  -- The golden is the list of ways: each one appears in it against the line
  -- that provoked it, and the one suppression in that module which does answer
  -- for a finding is the one absent from it.
  describe "self-weeding" $ do
    -- What kind of complaint it is lives in the golden below; here it is only
    -- that there is one, which is what a wrapper deciding whether to fail asks.
    it "fails the run" $ do
      report <- runCheck shippedRules noHieDirectories =<< rootAt selfWeeding
      isClean report `shouldBe` False

    it "reports every suppression that has stopped being relevant" $
      goldenTextFile (resourceDir </> "self-weeding.golden") (renderedReportFor selfWeeding)

  -- A suppression can also fail by being somewhere it cannot attach, which is
  -- not the same as being irrelevant: it answers for nothing because it reaches
  -- nothing. One module per placement where that happens, so that a change to
  -- comment attachment cannot quietly turn one of them into an accepted
  -- suppression that covers more than whoever wrote it meant.
  describe "misplaced" $ do
    it "fails the run" $ do
      report <- runCheck shippedRules noHieDirectories =<< rootAt misplaced
      isClean report `shouldBe` False

    it "reports a site-scoped suppression in each place one cannot attach" $
      goldenTextFile (resourceDir </> "misplaced.golden") (renderedReportFor misplaced)

selfWeeding :: FilePath
selfWeeding = resourceDir </> "self-weeding"

misplaced :: FilePath
misplaced = resourceDir </> "misplaced"

-- | What a person would see, which is what the goldens are of.
renderedReportFor :: FilePath -> IO Text
renderedReportFor dir = do
  root <- rootAt dir
  report <- runCheck shippedRules noHieDirectories root
  (sources, missing) <- sourcesForReport [root] report
  pure (renderReport shippedRules sources (report <> complaintsReport missing))

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: FilePath -> IO SourceRoot
rootAt dir = do
  absDir <- resolveDir' dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}

todoFinding :: Finding
todoFinding =
  Finding
    { findingRule = RuleId "CommentBareTodo",
      findingScope = ScopeOfDecl exampleModule (DeclName "loose"),
      findingSpan = spanAt 3,
      findingMessage = "a bare marker"
    }

exampleModule :: ModuleRef
exampleModule = ModuleRef {moduleRefComponent = ComponentName "lib", moduleRefModule = ModuleKey "Thing"}

-- | A span of a whole line, which is the shape a real one has: GHC gives an
-- extent, and a span that starts and ends in one place is the encoding of a
-- whole file rather than of anything in one. See 'isWholeFileSpan'.
spanAt :: Int -> Span
spanAt line =
  Span
    { spanFile = exampleFile,
      spanStart = Position {positionLine = line, positionCol = 1},
      spanEnd = Position {positionLine = line, positionCol = 40}
    }

-- | A path spelled out here rather than parsed, so that a spec asserting on a
-- span is not also asserting that the parser works.
exampleFile :: RelPath
exampleFile = RelPath $(mkRelFile "thing/src/Thing.hs")

-- | The reasons here are written as literals, so a failure is a test that
-- spells an empty one rather than anything about the tool.
givenReason :: Text -> IO NonEmptyText
givenReason t =
  maybe (expectationFailure (unwords ["Empty reason in this spec:", T.unpack t])) pure (nonEmptyText t)

parsed :: Text -> Either Text AnnotationFact
parsed = parsedIn StyleLine

parsedIn :: CommentStyle -> Text -> Either Text AnnotationFact
parsedIn = parsedWith (AttachedToDecl (DeclName "loose"))

parsedWith :: Attachment -> CommentStyle -> Text -> Either Text AnnotationFact
parsedWith attachment style text =
  parseAnnotation
    shippedRules
    exampleModule
    CommentFact
      { commentFactSpan = spanAt 1,
        commentFactStyle = style,
        commentFactText = text,
        commentFactAttachment = attachment
      }

withParsed :: Text -> (AnnotationFact -> IO ()) -> IO ()
withParsed text act = case parsed text of
  Left err -> expectationFailure (T.unpack err)
  Right a -> act a
