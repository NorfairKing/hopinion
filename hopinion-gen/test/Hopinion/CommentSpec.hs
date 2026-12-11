{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Hopinion.CommentSpec (spec) where

import Control.Monad (unless)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Comment
import Hopinion.Facts.Component
import Hopinion.Facts.Gen ()
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Run (factsForFile, factsForSource)
import Path (Dir, File, Path, Rel, addExtension, fileExtension, filename, parent, parseRelFile, reldir, relfile, toFilePath, (</>))
import Path.IO (forgivingAbsence, getModificationTime)
import System.Process (readProcess)
import Test.Syd
import Test.Syd.Aeson
import Test.Syd.Validity

spec :: Spec
spec = do
  -- One module per attachment case, each beside the golden of what hopinion
  -- makes of it.
  let resourceDir :: Path Rel Dir
      resourceDir = [reldir|test_resources/Comment|]

  -- ormolu does not preserve what these comments are about, so hopinion cannot
  -- either, and asserting that it does would be asserting something false.
  --
  -- A comment at the end of a @do@ block is moved to column zero with a blank
  -- line above it, which is exactly the shape that means "attached to nothing".
  -- The reformatting changes the meaning, so the attachment changing with it is
  -- correct.
  --
  -- An annotation pragma naming something other than the declaration under it
  -- has a blank line put after it, which separates the comment above the pragma
  -- from that declaration. Same story: the layout it is read against is the
  -- layout that changed.
  let formatSensitive :: [Path Rel File]
      formatSensitive =
        [ [relfile|07-end-of-do-block.hs|],
          [relfile|30-above-an-ann-pragma-for-another-name.hs|]
        ]

  let subjectOf :: Attachment -> Text
      subjectOf = \case
        AttachmentToDecl d -> T.concat ["decl ", unDeclName d]
        AttachmentToStatement d _ -> T.concat ["statement in ", unDeclName d]
        AttachmentToImport m -> T.concat ["import of ", unModuleKey m]
        AttachmentToFile -> "file"
        AttachmentToExportList -> "export list"
        AttachmentToNothing -> "unattached"

  -- What each comment is about, in order, with the positions left out.
  let subjects :: ModuleContext -> [Text]
      subjects mf = map (subjectOf . commentFactAttachment) (moduleContextComments mf)

  describe "RawComment" $ genValidSpec @RawComment

  describe "commentBlocks" $
    it "puts every comment in exactly one block, in source order" $
      forAllValid $ \ls ->
        forAllValid $ \comments -> do
          let ctx = mkCommentContext ls comments [] [] Nothing Nothing
          let blocks = commentBlocks ctx comments
          concatMap commentBlockComments blocks `shouldBe` comments

  scenarioDir resourceDir $ \entry -> do
    let path = resourceDir </> entry
    if fileExtension path == Just ".hs"
      then do
        golden <- runIO (addExtension ".json" =<< addExtension ".golden" path)
        -- The comment facts themselves, through the codec they already have. A
        -- bespoke rendering would be a second format for the same data, with
        -- its own names for every style and attachment to keep in step with the
        -- codec's. This way there is one format, and the golden doubles as a
        -- test that the codec reads back what it wrote on real modules rather
        -- than only on generated ones, which is what goldenJSONValueFile
        -- asserts.
        it "attaches every comment to what the golden says" $
          goldenJSONValueFile (toFilePath golden) $
            moduleContextComments <$> factsForFile shippedRules path [] ComponentKindLib

        -- Attachment is anchored to structure rather than to layout, so
        -- reformatting must not move a comment from one subject to another, and
        -- must not lose one.
        --
        -- Only the subject is compared. Spans move, and ormolu also
        -- rewrites a trailing @-- ^@ on a record field into a leading @-- |@,
        -- which changes the comment without changing what it is about.
        unless (filename path `elem` formatSensitive) $
          it "attaches the same way after ormolu" $ do
            before' <- subjects <$> factsForFile shippedRules path [] ComponentKindLib
            original <- TIO.readFile (toFilePath path)
            formatted <-
              T.pack
                <$> readProcess "ormolu" ["--stdin-input-file", toFilePath path] (T.unpack original)
            after' <- subjects <$> factsForSource shippedRules path [] ComponentKindLib formatted
            after' `shouldBe` before'
      else
        -- Nothing else belongs here, so a stray file fails rather than sitting
        -- unread, and a golden whose module was deleted fails with it.
        it "is a golden belonging to a module beside it" $
          case T.stripSuffix ".golden.json" (T.pack (toFilePath (filename path))) of
            Nothing ->
              expectationFailure (unwords ["Neither a module nor its golden:", toFilePath path])
            Just moduleName -> do
              moduleFile <- (parent path </>) <$> parseRelFile (T.unpack moduleName)
              present <- forgivingAbsence (getModificationTime moduleFile)
              isJust present `shouldBe` True
