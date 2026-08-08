{-# LANGUAGE OverloadedStrings #-}

module Hopinion.AnnotationSpec (spec) where

import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Annotation
import Hopinion.Facts
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Run
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, takeExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

-- | One miniature repository per thing a suppression can be doing: answering
-- for a finding, waiting to be written, or no longer relevant. Each one beside
-- the golden of what the tool makes of it.
resourceDir :: FilePath
resourceDir = "test_resources/Annotation"

spec :: Spec
spec = do
  it "has a project for each of the three states a suppression can be in" $ do
    entries <- listDirectory resourceDir
    sort entries
      `shouldBe` [ "self-weeding",
                   "self-weeding.golden",
                   "suppressed",
                   "to-annotate",
                   "to-annotate.golden"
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
            { annotationFactRule = CommentBareTodo,
              annotationFactScope = ScopeOfDecl exampleModule (DeclName "loose"),
              annotationFactPrecision = PrecisionDecl,
              annotationFactReason = ReasonGiven reason,
              annotationFactSpan = spanAt 1
            }
    it "records the adoption reason as its own case" $
      parsed (T.concat ["[allow:CommentBareTodo] ", adoptionReasonText])
        `shouldBe` Right
          AnnotationFact
            { annotationFactRule = CommentBareTodo,
              annotationFactScope = ScopeOfDecl exampleModule (DeclName "loose"),
              annotationFactPrecision = PrecisionDecl,
              annotationFactReason = ReasonAdoption,
              annotationFactSpan = spanAt 1
            }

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
              suppressionOverBroad = [(a, 2)]
            }

  describe "suppressed" $
    it "is clean, because every finding in it is suppressed" $ do
      report <- runCheck (rootAt (resourceDir </> "suppressed"))
      complaintsIn report `shouldBe` emptyReport

  -- The keystone. On-by-default with unlimited local escapes is only safe while
  -- a suppression cannot outlive its reason, so every way one can stop being
  -- relevant has to fail the run rather than sit there.
  --
  -- The golden is the list of ways: each one appears in it against the line
  -- that provoked it, and the one suppression in that module which does answer
  -- for a finding is the one absent from it.
  describe "self-weeding" $ do
    -- Exit 3 rather than merely non-zero: a broken suppression is the tool
    -- being unable to judge, which is a different thing from a finding, and a
    -- caller has to be able to tell them apart.
    it "fails the run" $ do
      report <- runCheck (rootAt selfWeeding)
      exitCodeFor report `shouldBe` ExitFailure 3

    it "reports every suppression that has stopped being relevant" $
      goldenTextFile (resourceDir </> "self-weeding.golden") (renderedReportFor selfWeeding)

  describe "to-annotate" $ do
    -- The golden is the annotated tree, module for module, so between them the
    -- goldens say what annotate does to a module: where it puts the annotation
    -- relative to an existing comment, and that it leaves every other byte
    -- alone. Latin1.hs holds a byte no UTF-8 decoder can read and ends without
    -- a newline, and reading is lenient, so writing decoded text back would
    -- replace both. Hence bytes rather than text.
    scenarioDirRecur toAnnotate $ \path ->
      if takeExtension path == ".hs"
        then
          it "is annotated as its golden says" $
            goldenByteStringFile (goldenFor path) (annotatedFile path)
        else
          it "is the cabal file that makes this a project" $
            takeExtension path `shouldBe` ".cabal"

    it "reaches a fixed point: one pass makes the tree clean, a second changes nothing" $
      withCopyOfToAnnotate $ \project -> do
        before' <- runCheck (rootAt project)
        runReportFindings before' `shouldNotBe` []

        (_, inserted) <- runAnnotate (rootAt project)
        inserted `shouldBe` length (runReportFindings before')
        afterFirst <- readTree project

        clean <- runCheck (rootAt project)
        complaintsIn clean `shouldBe` emptyReport

        (_, insertedAgain) <- runAnnotate (rootAt project)
        insertedAgain `shouldBe` 0
        afterSecond <- readTree project
        afterSecond `shouldBe` afterFirst

selfWeeding :: FilePath
selfWeeding = resourceDir </> "self-weeding"

-- | Everything a run has to complain about, with the counts and inventories
-- that are true of a clean run too left out, so that "nothing to complain
-- about" is one assertion against 'emptyReport' rather than a field at a time.
complaintsIn :: RunReport -> RunReport
complaintsIn report =
  report
    { runReportAbstentions = [],
      runReportAnnotations = [],
      runReportRulesRun = []
    }

-- | What a person would see, which is what the goldens are of.
renderedReportFor :: FilePath -> IO Text
renderedReportFor dir = do
  report <- runCheck (rootAt dir)
  sources <- sourcesForReport [rootAt dir] report
  pure (renderReport sources report)

toAnnotate :: FilePath
toAnnotate = resourceDir </> "to-annotate"

-- | The goldens mirror the project they are of, so a module and the golden of
-- its annotated self sit at the same place in two trees.
goldenFor :: FilePath -> FilePath
goldenFor path = resourceDir </> "to-annotate.golden" </> makeRelative toAnnotate path

-- | One module of the to-annotate project after a pass of @annotate@ over a
-- copy of it.
annotatedFile :: FilePath -> IO BS.ByteString
annotatedFile path = withCopyOfToAnnotate $ \project -> do
  _ <- runAnnotate (rootAt project)
  BS.readFile (project </> makeRelative toAnnotate path)

-- | @annotate@ writes to the tree it is given, so it gets a copy.
withCopyOfToAnnotate :: (FilePath -> IO a) -> IO a
withCopyOfToAnnotate act = withSystemTempDirectory "hopinion-annotate" $ \tmp -> do
  let project = tmp </> "project"
  copyTree toAnnotate project
  act project

rootAt :: FilePath -> SourceRoot
rootAt dir = SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}

todoFinding :: Finding
todoFinding =
  Finding
    { findingRule = CommentBareTodo,
      findingScope = ScopeOfDecl exampleModule (DeclName "loose"),
      findingSpan = spanAt 3,
      findingMessage = "a bare marker"
    }

exampleModule :: ModuleKey
exampleModule = ModuleKey "Thing"

spanAt :: Int -> Span
spanAt line =
  let p = Position {positionLine = line, positionCol = 1}
   in Span {spanFile = RelPath "thing/src/Thing.hs", spanStart = p, spanEnd = p}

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
    exampleModule
    CommentFact
      { commentFactSpan = spanAt 1,
        commentFactStyle = style,
        commentFactText = text,
        commentFactAttachment = attachment
      }

copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
  createDirectoryIfMissing True to
  entries <- listDirectory from
  mapM_ copyEntry entries
  where
    copyEntry e = do
      isDir <- doesDirectoryExist (from </> e)
      if isDir then copyTree (from </> e) (to </> e) else copyFile (from </> e) (to </> e)

-- | Bytes rather than text, because one of the modules in the tree is not
-- valid UTF-8 and staying that way is the point of the goldens above.
readTree :: FilePath -> IO [(FilePath, BS.ByteString)]
readTree dir = do
  entries <- listDirectory dir
  concat
    <$> mapM
      ( \e -> do
          isDir <- doesDirectoryExist (dir </> e)
          if isDir
            then readTree (dir </> e)
            else do
              contents <- BS.readFile (dir </> e)
              pure [(dir </> e, contents)]
      )
      entries

withParsed :: Text -> (AnnotationFact -> IO ()) -> IO ()
withParsed text act = case parsed text of
  Left err -> expectationFailure (T.unpack err)
  Right a -> act a
