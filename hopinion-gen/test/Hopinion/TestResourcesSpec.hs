{-# LANGUAGE OverloadedStrings #-}

-- | Every directory of test resources belongs to exactly one spec, and says so
-- in its name: @test_resources/Comment@ belongs to @Hopinion.CommentSpec@.
--
-- That is what this asserts, in both directions. A directory nobody reads fails
-- here rather than sitting there being mistaken for coverage, and a directory
-- whose spec was deleted fails with it. Each owning spec then asserts the same
-- thing one level down, over its own contents.
module Hopinion.TestResourcesSpec (spec) where

import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))
import Test.Syd

resourceDir :: FilePath
resourceDir = "test_resources"

spec :: Spec
spec = do
  entries <- runIO (listDirectory resourceDir)
  mapM_ ownedSpec entries

ownedSpec :: FilePath -> Spec
ownedSpec entry =
  it (unwords [entry, "belongs to Hopinion." ++ entry ++ "Spec"]) $ do
    let owner = "test" </> "Hopinion" </> entry ++ "Spec.hs"
    exists <- doesFileExist owner
    if exists
      then pure ()
      else
        expectationFailure
          ( unwords
              [ "The resources in",
                resourceDir </> entry,
                "have no spec.",
                "Either read them from",
                owner,
                "or delete them."
              ]
          )
