{-# LANGUAGE OverloadedStrings #-}

-- | Every directory of test resources belongs to exactly one spec, and says so
-- in its name: @test_resources/Comment@ belongs to @Hopinion.CommentSpec@.
--
-- That is what this asserts, in both directions. A directory nobody reads fails
-- here rather than sitting there being mistaken for coverage, and a directory
-- whose spec was deleted fails with it. Each owning spec then asserts the same
-- thing one level down, over its own contents.
module Hopinion.TestResourcesSpec (spec) where

import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Syd

resourceDir :: FilePath
resourceDir = "test_resources"

specDir :: FilePath
specDir = "test" </> "Hopinion"

spec :: Spec
spec = do
  entries <- runIO (listDirectory resourceDir)
  -- The spec directory listed once rather than a question asked per resource:
  -- one answer about what is there cannot be true for one entry and false for
  -- the next.
  specs <- runIO (listDirectory specDir)
  mapM_ (ownedSpec specs) entries

ownedSpec :: [FilePath] -> FilePath -> Spec
ownedSpec specs entry =
  it (unwords [entry, "belongs to Hopinion." ++ entry ++ "Spec"]) $
    if (entry ++ "Spec.hs") `elem` specs
      then pure ()
      else
        expectationFailure
          ( unwords
              [ "The resources in",
                resourceDir </> entry,
                "have no spec.",
                "Either read them from",
                specDir </> entry ++ "Spec.hs",
                "or delete them."
              ]
          )
