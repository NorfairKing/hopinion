{-# LANGUAGE OverloadedStrings #-}

module Hopinion.StoreSpec (spec) where

import Database.Persist (insertKey)
import Hopinion.Facts
import Hopinion.Store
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
      insertKey
        (StoredMetaKey format)
        StoredMeta
          { storedMetaFormatVersion = format,
            storedMetaToolVersion = toolVersionText currentToolVersion
          }
      writtenByAnotherVersion
    other `shouldBe` True
  -- Both halves of the stamp are checked, and against each other rather than
  -- one at a time, so a store whose format this tool does understand and whose
  -- tool version it does not has to be refused as well.
  it "says yes about a store stamped with another tool version" $ do
    other <- withMemoryStore [] $ do
      let format = formatVersionInt currentFormatVersion
      insertKey
        (StoredMetaKey format)
        StoredMeta
          { storedMetaFormatVersion = format,
            storedMetaToolVersion = "0.0.0-from-somewhere-else"
          }
      writtenByAnotherVersion
    other `shouldBe` True
