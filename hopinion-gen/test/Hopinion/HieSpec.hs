{-# LANGUAGE OverloadedStrings #-}

-- | The reader, against a @.hie@ file a compiler really wrote.
--
-- This is the one component that is locked to a compiler version, and it is
-- exercised end to end only through the Nix checks, three derivations away from
-- where a failure would be. So the fixture is compiled here, by the @ghc@ that
-- is on the path, which is the same one that built this suite.
--
-- No fixture directory: the module is two lines and its point is what the
-- compiler makes of it, so writing it out beside the assertion says more than a
-- file elsewhere would.
module Hopinion.HieSpec (spec) where

import qualified Data.Set as S
import qualified Data.Text as T
import Hopinion.Hie
import System.FilePath (takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess)
import Test.Syd

spec :: Spec
spec = describe "readCompiledModule" $ do
  it "reads the names a module mentions, generated ones included" $
    withCompiled fixture $ \compiled -> do
      compiledModuleName compiled `shouldBe` "Fixture"
      let names = compiledModuleNames compiled
      -- Written in the source, so nothing clever is being asserted yet.
      S.member "written" names `shouldBe` True
      -- Not written anywhere: the deriving clause is what makes GHC mention it,
      -- and finding it here is the whole reason a .hie file is read at all.
      S.member "Show" names `shouldBe` True
      S.member "NeverMentioned" names `shouldBe` False

  it "records the file it was compiled from, which is what tells two Mains apart" $
    withCompiled fixture $ \compiled ->
      -- As GHC was given it, which is why the path this is matched against is
      -- compared by trailing components rather than as text. See
      -- 'Hopinion.Compiled.sameSourceFile'.
      takeFileName (compiledModuleFile compiled) `shouldBe` "Fixture.hs"

  it "reports a file that is not a .hie file rather than throwing" $
    withSystemTempDirectory "hopinion-hie" $ \tmp -> do
      let path = tmp </> "Fixture.hie"
      writeFile path "this is not a hie file"
      result <- readCompiledModule path
      case result of
        Left _ -> pure ()
        Right compiled -> expectationFailure (unwords ["Read a module out of nothing:", show compiled])

fixture :: String
fixture =
  unlines
    [ "module Fixture where",
      "",
      "data Written = Written",
      "  deriving (Show)",
      "",
      "written :: Written",
      "written = Written"
    ]

-- | Compiled by the @ghc@ on the path, which is the one that built this suite,
-- so the file under test is one this reader is supposed to be able to read.
withCompiled :: String -> (CompiledModule -> IO ()) -> IO ()
withCompiled source act = withSystemTempDirectory "hopinion-hie" $ \tmp -> do
  writeFile (tmp </> "Fixture.hs") source
  _ <- readProcess "ghc" ["-v0", "-fwrite-ide-info", "-outputdir", tmp, "-hiedir", tmp, tmp </> "Fixture.hs"] ""
  result <- readCompiledModule (tmp </> "Fixture.hie")
  case result of
    Left err -> expectationFailure (T.unpack err)
    Right compiled -> act compiled
