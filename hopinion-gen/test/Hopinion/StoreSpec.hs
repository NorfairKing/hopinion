{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Hopinion.StoreSpec (spec) where

import qualified Data.Text as T
import Database.Persist (insertKey)
import Database.Persist.Sql (rawExecute)
import Hopinion.Facts
import Hopinion.Store
import Path (relfile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

spec :: Spec
spec = do
  -- A rule brings its own table, so a store written where a rule existed and
  -- merged where it does not is a merge with nowhere to put a row. It used to
  -- die inside SQLite saying `no such table`, which is a sentence about a name
  -- nobody chose from a run that had not written its report yet.
  --
  -- Turning a rule off no longer reaches this, because a store is migrated for
  -- every rule its executable has rather than for the ones a run makes. What is
  -- left is two different executables over one set of facts, and this is that.
  describe "mergeStore" $ do
    it "says which tables it has nowhere to put, rather than failing on a row" $
      withSystemTempDirectory "hopinion-store" $ \tmp -> do
        let foreign' = tmp </> "foreign.db"
        -- Raw, because what a rule's table is called is that rule's business
        -- and this is about a table this build has never heard of, which is
        -- what an executable with a rule this one lacks leaves behind.
        withStore [] foreign' $ do
          rawExecute "CREATE TABLE \"a_rule_we_do_not_have\" (\"id\" INTEGER PRIMARY KEY, \"what\" VARCHAR NOT NULL)" []
          rawExecute "INSERT INTO \"a_rule_we_do_not_have\" (\"what\") VALUES ('something')" []
        unmergeable <- withMemoryStore [] (mergeStore foreign')
        unmergeable
          `shouldBe` [ T.concat
                         [ "The facts in ",
                           T.pack foreign',
                           " hold a_rule_we_do_not_have, which this build of hopinion has no rule for",
                           " and so no table for. The package outputs and this run were made by",
                           " different executables."
                         ]
                     ]

    it "copies every table a store holds when this one has them all" $
      withSystemTempDirectory "hopinion-store" $ \tmp -> do
        let foreign' = tmp </> "foreign.db"
        withStore [] foreign' $
          insertKey
            (StoredPackageKey (PackageName "thing"))
            StoredPackage
              { storedPackageName = PackageName "thing",
                storedPackageRole = RoleMain,
                storedPackageCabal = RelPath [relfile|thing/thing.cabal|]
              }
        merged <- withMemoryStore [] $ do
          unmergeable <- mergeStore foreign'
          names <- packageNames
          pure (unmergeable, names)
        merged `shouldBe` ([], [PackageName "thing"])

  describe "writtenByAnotherVersion" $ do
    it "says no about a store this tool stamped" $ do
      other <- withMemoryStore [] $ do
        writeMeta
        writtenByAnotherVersion
      other `shouldBe` False
    it "says no about a store nobody stamped, because there is nothing there to disagree" $ do
      other <- withMemoryStore [] writtenByAnotherVersion
      other `shouldBe` False
    it "says yes about a store stamped with another format version" $ do
      other <- withMemoryStore [] $ do
        let format = formatVersionInt currentFormatVersion + 1
        insertKey (StoredMetaKey format) StoredMeta {storedMetaFormatVersion = format}
        writtenByAnotherVersion
      other `shouldBe` True
    -- Through the merge, which is the only path that ever puts a foreign stamp in
    -- a store, and the path the tool-version half of this stamp never survived:
    -- keyed on the format, a second store's row at this same format is dropped by
    -- the insert, so anything carried beside the format could not be seen here.
    it "says yes about a store merged from one written in another format" $
      withSystemTempDirectory "hopinion-store" $ \tmp -> do
        let foreign' = tmp </> "foreign.db"
        withStore [] foreign' $ do
          let format = formatVersionInt currentFormatVersion + 1
          insertKey (StoredMetaKey format) StoredMeta {storedMetaFormatVersion = format}
        other <- withMemoryStore [] $ do
          writeMeta
          _ <- mergeStore foreign'
          writtenByAnotherVersion
        other `shouldBe` True
