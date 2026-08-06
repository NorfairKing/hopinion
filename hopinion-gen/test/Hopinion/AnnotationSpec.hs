{-# LANGUAGE OverloadedStrings #-}

module Hopinion.AnnotationSpec (spec) where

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
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

annotationFixture :: FilePath
annotationFixture = "test/fixtures/annotation"

bareTodoFixture :: FilePath
bareTodoFixture = "test/fixtures/comment~bare-todo/bad.hs"

spec :: Spec
spec = do
  describe "parseAnnotation" $ do
    it "rejects a bare marker with no rule" $
      parsedRule "[ok] because" `shouldBe` Nothing
    it "rejects an unknown rule" $
      parsedRule "[ok:hs/no-such-rule] because" `shouldBe` Nothing
    it "rejects a suppression with no reason" $
      parsedRule "[ok:comment/bare-todo]" `shouldBe` Nothing
    it "rejects a comma list of rules" $
      parsedRule "[ok:comment/bare-todo,hs/genvalid-in-gen-package] because" `shouldBe` Nothing
    it "accepts a rule and a reason" $
      parsedRule "[ok:comment/bare-todo] because it is fine" `shouldBe` Just CommentBareTodo
    it "records the adoption reason as its own case" $
      fmap annotationFactReason (parsed (T.concat ["[ok:comment/bare-todo] ", adoptionReasonText]))
        `shouldBe` Right ReasonAdoption
    it "refuses to sit in a documentation comment" $
      fmap annotationFactRule (parsedIn StyleHaddockNext "[ok:comment/bare-todo] because")
        `shouldSatisfy` isLeft'
    it "refuses to be unattached" $
      fmap annotationFactRule (parsedWith Unattached StyleLine "[ok:comment/bare-todo] because")
        `shouldSatisfy` isLeft'

  describe "applySuppression" $ do
    it "leaves an unannotated finding alone" $ do
      let sup = applySuppression [] [todoFinding]
      suppressionRemaining sup `shouldBe` [todoFinding]
    it "reports an annotation that suppresses nothing" $
      withParsed "[ok:comment/bare-todo] because" $ \a -> do
        let sup = applySuppression [a] []
        suppressionUnused sup `shouldBe` [a]
    it "reports an annotation that suppresses more than one finding" $
      withParsed "[ok:comment/bare-todo] because" $ \a -> do
        let sup = applySuppression [a] [todoFinding, todoFinding]
        map snd (suppressionOverBroad sup) `shouldBe` [2]

  describe "the annotation fixture project" $ do
    it "is clean, because every finding in it is suppressed" $ do
      report <- runCheck (rootAt annotationFixture)
      runReportFailures report `shouldBe` []
      runReportFindings report `shouldBe` []
      runReportUnused report `shouldBe` []
      runReportProblems report `shouldBe` []

  describe "annotate" $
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
  let l = Loc {locFile = RelPath "thing/src/Thing.hs", locLine = line, locCol = 1}
   in Span {spanStart = l, spanEnd = l}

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
