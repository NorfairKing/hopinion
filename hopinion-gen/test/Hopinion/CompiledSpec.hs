{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Which @.hie@ file belongs to which module.
--
-- The interesting half of that is the file, not the module name: every
-- component with a @main-is@ has one called @Main@, so the name alone would let
-- one test suite's compiled module be read as another's.
module Hopinion.CompiledSpec (spec) where

import Hopinion.Compiled
import Hopinion.Facts
import Path (relfile)
import Test.Syd

spec :: Spec
spec = describe "sameSourceFile" $ do
  it "matches a path relative to the package against one relative to the repository" $
    sameSourceFile "src/Thing.hs" (RelPath [relfile|thing/src/Thing.hs|]) `shouldBe` True

  -- A build that hands the compiler absolute paths records absolute paths, and
  -- the directory it built in has nothing to do with the repository the module
  -- is named against. So it reads as a different file, which is the safe
  -- direction: the rule that asked learns nothing rather than the wrong thing.
  it "does not match a path from a build directory the repository knows nothing about" $
    sameSourceFile "/build/thing-0.0.0/src/Thing.hs" (RelPath [relfile|thing/src/Thing.hs|]) `shouldBe` False

  -- The case the whole check exists for. Two test suites, two files, one module
  -- name, and one .hie file surviving the collection.
  it "tells one component's Main from another's" $ do
    sameSourceFile "testa/Main.hs" (RelPath [relfile|thing-gen/testa/Main.hs|]) `shouldBe` True
    sameSourceFile "testa/Main.hs" (RelPath [relfile|thing-gen/testb/Main.hs|]) `shouldBe` False

  it "does not match a different module that happens to end the same way" $
    sameSourceFile "src/Other/Thing.hs" (RelPath [relfile|thing/src/Thing.hs|]) `shouldBe` False

  it "ignores a leading dot, which is how a build often names its own directory" $
    sameSourceFile "./src/Thing.hs" (RelPath [relfile|thing/src/Thing.hs|]) `shouldBe` True

  -- A file name on its own is not an identity, and this is the case that says
  -- so: Main.hs ends the path of every component that has a main-is, so
  -- accepting it would let one test suite's compiled module be read as
  -- another's, which is the whole reason the file is checked at all.
  it "refuses a bare file name, which would match every component's Main" $ do
    sameSourceFile "Main.hs" (RelPath [relfile|thing-gen/testa/Main.hs|]) `shouldBe` False
    sameSourceFile "Main.hs" (RelPath [relfile|thing-gen/testb/Main.hs|]) `shouldBe` False

  -- Agreeing about nothing read as agreement, because every pair drawn from an
  -- empty list agrees.
  it "refuses a path with nothing in it" $
    sameSourceFile "" (RelPath [relfile|thing/src/Thing.hs|]) `shouldBe` False
