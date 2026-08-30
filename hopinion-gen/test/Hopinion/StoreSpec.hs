{-# LANGUAGE OverloadedStrings #-}

module Hopinion.StoreSpec (spec) where

import Database.Persist (insertKey)
import Hopinion.Facts
import Hopinion.Store
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd

spec :: Spec
spec = describe "writtenByAnotherVersion" $ do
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
        mergeStore foreign'
        writtenByAnotherVersion
      other `shouldBe` True
