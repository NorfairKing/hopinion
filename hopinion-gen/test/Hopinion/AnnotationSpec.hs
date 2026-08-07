{-# LANGUAGE OverloadedStrings #-}

module Hopinion.AnnotationSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Annotation
import Hopinion.Facts
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Run
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

annotationFixture :: FilePath
annotationFixture = "test/fixtures/annotation"

bareTodoFixture :: FilePath
bareTodoFixture = "test/fixtures/CommentBareTodo/bad.hs"

spec :: Spec
spec = do
  describe "parseAnnotation" $ do
    it "rejects a bare marker with no rule" $
      parsedRule "[allow] because" `shouldBe` Nothing
    it "rejects an unknown rule" $
      parsedRule "[allow:NoSuchRule] because" `shouldBe` Nothing
    it "rejects a suppression with no reason" $
      parsedRule "[allow:CommentBareTodo]" `shouldBe` Nothing
    it "rejects a comma list of rules" $
      parsedRule "[allow:CommentBareTodo,HsGenValidInGenPackage] because" `shouldBe` Nothing
    it "accepts a rule and a reason" $
      parsedRule "[allow:CommentBareTodo] because it is fine" `shouldBe` Just CommentBareTodo
    it "records the adoption reason as its own case" $
      fmap annotationFactReason (parsed (T.concat ["[allow:CommentBareTodo] ", adoptionReasonText]))
        `shouldBe` Right ReasonAdoption
    it "refuses to sit in a documentation comment" $
      fmap annotationFactRule (parsedIn StyleHaddockNext "[allow:CommentBareTodo] because")
        `shouldSatisfy` isLeft'
    it "refuses to be unattached" $
      fmap annotationFactRule (parsedWith Unattached StyleLine "[allow:CommentBareTodo] because")
        `shouldSatisfy` isLeft'

  describe "applySuppression" $ do
    it "leaves an unannotated finding alone" $ do
      let sup = applySuppression [] [todoFinding]
      suppressionRemaining sup `shouldBe` [todoFinding]
    it "reports an annotation that suppresses nothing" $
      withParsed "[allow:CommentBareTodo] because" $ \a -> do
        let sup = applySuppression [a] []
        suppressionUnused sup `shouldBe` [a]
    it "reports an annotation that suppresses more than one finding" $
      withParsed "[allow:CommentBareTodo] because" $ \a -> do
        let sup = applySuppression [a] [todoFinding, todoFinding]
        map snd (suppressionOverBroad sup) `shouldBe` [2]

  describe "the annotation fixture project" $ do
    it "is clean, because every finding in it is suppressed" $ do
      report <- runCheck (rootAt annotationFixture)
      runReportFailures report `shouldBe` []
      runReportFindings report `shouldBe` []
      runReportUnused report `shouldBe` []
      runReportProblems report `shouldBe` []

  -- The keystone. On-by-default with unlimited local escapes is only safe while
  -- a suppression cannot outlive its reason, so every way one can stop being
  -- relevant has to fail the run rather than sit there.
  describe "self-weeding" $ do
    it "fails the run" $ do
      report <- runCheck (rootAt selfWeedingFixture)
      exitCodeFor report `shouldNotBe` ExitSuccess

    it "reports a suppression that answers for nothing" $ do
      unused <- unusedLinesIn selfWeedingFixture
      unused `shouldContain` [9]

    it "reports a second suppression riding on the first one's back" $ do
      unused <- unusedLinesIn selfWeedingFixture
      unused `shouldContain` [5]

    it "keeps the suppression that does answer for the finding" $ do
      unused <- unusedLinesIn selfWeedingFixture
      unused `shouldSatisfy` notElem 4

    it "reports a suppression naming a rule that no longer exists" $ do
      problems <- problemsIn selfWeedingFixture
      problems `shouldContain` [13]

    it "reports a suppression with no reason" $ do
      problems <- problemsIn selfWeedingFixture
      problems `shouldContain` [17]

    it "reports a suppression that names no rule" $ do
      problems <- problemsIn selfWeedingFixture
      problems `shouldContain` [21]

    it "reports a suppression in a file no component claims" $ do
      report <- runCheck (rootAt selfWeedingFixture)
      map (relPathText . spanFile . annotationProblemSpan) (runReportProblems report)
        `shouldContain` ["thing/src/Orphan.hs"]

  describe "annotate" $ do
    it "changes no byte it did not write, and no trailing newline" $
      withSystemTempDirectory "hopinion-bytes" $ \tmp -> do
        let project = tmp </> "project"
        copyTree annotationFixture project
        let path = project </> "thing" </> "src" </> "Bad.hs"
        createDirectoryIfMissing True (project </> "thing" </> "src")
        -- A byte no UTF-8 decoder can read, and no newline at the end. Reading
        -- is lenient, so writing decoded text back would replace both.
        BS.writeFile path (BS8.pack "module Bad where\n\n-- TODO fix this\n-- Caf\233 latin-1\nbad :: Int\nbad = 1")
        addExposedModule (project </> "thing" </> "thing.cabal")

        before' <- BS.readFile path
        (_, inserted) <- runAnnotate (rootAt project)
        inserted `shouldNotBe` 0
        after' <- BS.readFile path

        BS.count 233 after' `shouldBe` BS.count 233 before'
        BS.isSuffixOf (BS8.pack "\n") after' `shouldBe` False
        BS.isInfixOf (BS8.pack "[allow:CommentBareTodo]") after' `shouldBe` True

    it "reaches a fixed point: one pass makes the tree clean, a second changes nothing" $
      withSystemTempDirectory "hopinion-annotate" $ \tmp -> do
        let project = tmp </> "project"
        copyTree annotationFixture project
        -- The suppressed findings are already annotated, so give the tree
        -- something to annotate.
        createDirectoryIfMissing True (project </> "thing" </> "src")
        copyFile bareTodoFixture (project </> "thing" </> "src" </> "Bad.hs")
        addExposedModule (project </> "thing" </> "thing.cabal")
        rewriteModuleHeader (project </> "thing" </> "src" </> "Bad.hs")

        before' <- runCheck (rootAt project)
        runReportFindings before' `shouldNotBe` []

        (_, inserted) <- runAnnotate (rootAt project)
        inserted `shouldNotBe` 0
        afterFirst <- readTree project

        clean <- runCheck (rootAt project)
        runReportFindings clean `shouldBe` []
        runReportFailures clean `shouldBe` []

        (_, insertedAgain) <- runAnnotate (rootAt project)
        insertedAgain `shouldBe` 0
        afterSecond <- readTree project
        afterSecond `shouldBe` afterFirst

selfWeedingFixture :: FilePath
selfWeedingFixture = "test/fixtures/self-weeding"

-- | The lines the suppressions that answer for nothing are written on.
unusedLinesIn :: FilePath -> IO [Int]
unusedLinesIn dir = do
  report <- runCheck (rootAt dir)
  pure (map (positionLine . spanStart . annotationFactSpan) (runReportUnused report))

-- | The lines the comments that meant to be suppressions and are not are
-- written on.
problemsIn :: FilePath -> IO [Int]
problemsIn dir = do
  report <- runCheck (rootAt dir)
  pure (map (positionLine . spanStart . annotationProblemSpan) (runReportProblems report))

rootAt :: FilePath -> SourceRoot
rootAt dir = SourceRoot {sourceRootDir = dir, sourceRootPrefix = ""}

todoFinding :: Finding
todoFinding =
  Finding
    { findingRule = CommentBareTodo,
      findingScope = ScopeOfDecl fixtureModule (DeclName "loose"),
      findingSpan = spanAt 3,
      findingMessage = "a bare marker"
    }

fixtureModule :: ModuleKey
fixtureModule = ModuleKey "Thing"

spanAt :: Int -> Span
spanAt line =
  let p = Position {positionLine = line, positionCol = 1}
   in Span {spanFile = RelPath "thing/src/Thing.hs", spanStart = p, spanEnd = p}

parsed :: Text -> Either Text AnnotationFact
parsed = parsedIn StyleLine

parsedIn :: CommentStyle -> Text -> Either Text AnnotationFact
parsedIn = parsedWith (AttachedToDecl (DeclName "loose"))

parsedWith :: Attachment -> CommentStyle -> Text -> Either Text AnnotationFact
parsedWith attachment style text =
  parseAnnotation
    fixtureModule
    CommentFact
      { commentFactSpan = spanAt 1,
        commentFactStyle = style,
        commentFactText = text,
        commentFactAttachment = attachment
      }

parsedRule :: Text -> Maybe RuleId
parsedRule t = either (const Nothing) (Just . annotationFactRule) (parsed t)

isLeft' :: Either a b -> Bool
isLeft' e = case e of
  Left _ -> True
  Right _ -> False

copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
  createDirectoryIfMissing True to
  entries <- listDirectory from
  mapM_ copyEntry entries
  where
    copyEntry e = do
      isDir <- doesDirectoryExist (from </> e)
      if isDir then copyTree (from </> e) (to </> e) else copyFile (from </> e) (to </> e)

readTree :: FilePath -> IO [(FilePath, Text)]
readTree dir = do
  entries <- listDirectory dir
  concat
    <$> mapM
      ( \e -> do
          isDir <- doesDirectoryExist (dir </> e)
          if isDir
            then readTree (dir </> e)
            else do
              contents <- TIO.readFile (dir </> e)
              pure [(dir </> e, contents)]
      )
      entries

addExposedModule :: FilePath -> IO ()
addExposedModule cabalFile = do
  contents <- TIO.readFile cabalFile
  TIO.writeFile cabalFile (T.replace "      Thing\n" "      Thing\n      Bad\n" contents)

rewriteModuleHeader :: FilePath -> IO ()
rewriteModuleHeader path = do
  contents <- TIO.readFile path
  TIO.writeFile path (T.replace "module Fixture where" "module Bad where" contents)

withParsed :: Text -> (AnnotationFact -> IO ()) -> IO ()
withParsed text act = case parsed text of
  Left err -> expectationFailure (T.unpack err)
  Right a -> act a
