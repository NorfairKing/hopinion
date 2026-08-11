{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Hopinion.AnnotationSpec (spec) where

import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Annotation
import Hopinion.Comment
import Hopinion.Facts
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Run
import Path (mkRelFile)
import Path.IO (resolveDir')
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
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

  -- What the report offers a reader and what annotate writes into the file are
  -- the same text, from here, because a hint that suggests something the parser
  -- then rejects is worse than no hint. The rejection is real: a site-scoped
  -- comment at the top of a file is attached to the file, and 'parseAnnotation'
  -- refuses that above.
  describe "suppressionFor" $ do
    it "is site-scoped for a finding about code" $
      suppressionFor todoFinding {findingSpan = spanAt 7} "because"
        `shouldBe` "-- [allow:CommentBareTodo] because"
    it "is file-scoped for a finding about a whole file" $
      suppressionFor todoFinding {findingSpan = wholeFileSpan exampleFile} "because"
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

  describe "suppressed" $
    it "is clean, because every finding in it is suppressed" $ do
      report <- runCheck noHieDirectories =<< rootAt (resourceDir </> "suppressed")
      runReportComplaints report `shouldBe` mempty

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
      report <- runCheck noHieDirectories =<< rootAt selfWeeding
      isClean report `shouldBe` False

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
        before' <- runCheck noHieDirectories =<< rootAt project
        complaintsFindings (runReportComplaints before') `shouldNotBe` []

        (_, inserted) <- runAnnotate noHieDirectories =<< rootAt project
        inserted `shouldBe` length (complaintsFindings (runReportComplaints before'))
        afterFirst <- readTree project

        clean <- runCheck noHieDirectories =<< rootAt project
        runReportComplaints clean `shouldBe` mempty

        (_, insertedAgain) <- runAnnotate noHieDirectories =<< rootAt project
        insertedAgain `shouldBe` 0
        afterSecond <- readTree project
        afterSecond `shouldBe` afterFirst

selfWeeding :: FilePath
selfWeeding = resourceDir </> "self-weeding"

-- | What a person would see, which is what the goldens are of.
renderedReportFor :: FilePath -> IO Text
renderedReportFor dir = do
  root <- rootAt dir
  report <- runCheck noHieDirectories root
  (sources, missing) <- sourcesForReport [root] report
  pure (renderReport sources (report <> complaintsReport missing))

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
  _ <- runAnnotate noHieDirectories =<< rootAt project
  BS.readFile (project </> makeRelative toAnnotate path)

-- | @annotate@ writes to the tree it is given, so it gets a copy.
withCopyOfToAnnotate :: (FilePath -> IO a) -> IO a
withCopyOfToAnnotate act = withSystemTempDirectory "hopinion-annotate" $ \tmp -> do
  let project = tmp </> "project"
  copyTree toAnnotate project
  act project

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: FilePath -> IO SourceRoot
rootAt dir = do
  absDir <- resolveDir' dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}

todoFinding :: Finding
todoFinding =
  Finding
    { findingRule = CommentBareTodo,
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
