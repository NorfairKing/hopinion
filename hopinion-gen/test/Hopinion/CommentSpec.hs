{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Hopinion.CommentSpec (spec) where

import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Comment
import Hopinion.Facts
import Hopinion.Facts.Gen ()
import Hopinion.Run (factsForFile)
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import System.Process (readProcess)
import Test.Syd
import Test.Syd.Aeson
import Test.Syd.Validity

attachmentFixtureDir :: FilePath
attachmentFixtureDir = "test/fixtures/attachment"

spec :: Spec
spec = do
  describe "RawComment" $ genValidSpec @RawComment

  describe "commentBlocks" $
    it "puts every comment in exactly one block, in source order" $
      forAllValid $ \ls ->
        forAllValid $ \comments -> do
          let ctx = mkCommentContext ls comments [] Nothing Nothing
          let blocks = commentBlocks ctx comments
          concatMap commentBlockComments blocks `shouldBe` comments

  fixtures <- runIO (sort . filter ((== ".hs") . takeExtension) <$> listDirectory attachmentFixtureDir)

  describe "attachComments" $
    mapM_ attachmentFixtureSpec fixtures

  describe "attachComments under ormolu" $
    mapM_ ormoluInvarianceSpec (filter (`notElem` formatSensitive) fixtures)

-- | ormolu does not preserve what these comments are about, so hopinion cannot
-- either, and asserting that it does would be asserting something false.
--
-- A comment at the end of a @do@ block is moved to column zero with a blank
-- line above it, which is exactly the shape that means "attached to nothing".
-- The reformatting changes the meaning, so the attachment changing with it is
-- correct.
formatSensitive :: [FilePath]
formatSensitive = ["07-end-of-do-block.hs"]

-- | The comment facts themselves, through the codec they already have.
--
-- A bespoke rendering would be a second format for the same data, with its own
-- names for every style and attachment to keep in step with the codec's. This
-- way there is one format, and the golden doubles as a test that the codec
-- reads back what it wrote on real modules rather than only on generated ones,
-- which is what goldenJSONValueFile asserts.
attachmentFixtureSpec :: FilePath -> Spec
attachmentFixtureSpec name =
  it name $
    goldenJSONValueFile (attachmentFixtureDir </> name ++ ".golden.json") $
      moduleFactsComments <$> factsForFile (attachmentFixtureDir </> name) [] ComponentLib

-- | Attachment is anchored to structure rather than to layout, so reformatting
-- must not move a comment from one subject to another, and must not lose one.
--
-- Only the subject is compared. Spans obviously move, and ormolu also rewrites
-- a trailing @-- ^@ on a record field into a leading @-- |@, which changes the
-- comment without changing what it is about.
ormoluInvarianceSpec :: FilePath -> Spec
ormoluInvarianceSpec name =
  it name $ do
    let path = attachmentFixtureDir </> name
    before' <- subjects <$> factsForFile path [] ComponentLib
    original <- TIO.readFile path
    formatted <- T.pack <$> readProcess "ormolu" ["--stdin-input-file", path] (T.unpack original)
    after' <- withSystemTempFile "hopinion-ormolu.hs" $ \tmp h -> do
      hClose h
      TIO.writeFile tmp formatted
      subjects <$> factsForFile tmp [] ComponentLib
    after' `shouldBe` before'

-- | What each comment is about, in order, with the positions left out.
subjects :: ModuleFacts -> [Text]
subjects mf = map (subjectOf . commentFactAttachment) (moduleFactsComments mf)

subjectOf :: Attachment -> Text
subjectOf a = case a of
  AttachedToDecl d -> T.concat ["decl ", declNameText d]
  AttachedToStatement d _ -> T.concat ["statement in ", declNameText d]
  AttachedToFile -> "file"
  AttachedToExportList -> "export list"
  Unattached -> "unattached"
