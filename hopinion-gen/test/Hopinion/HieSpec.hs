{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The two readers, against files a compiler really wrote.
--
-- This is the one component that is locked to a compiler version, and it is
-- exercised end to end only through the Nix checks, three derivations away from
-- where a failure would be. So the fixture is compiled here, by the @ghc@ that
-- is on the path, which is the same one that built this suite.
--
-- The fixture really splices, because everything these readers exist for is
-- about code that is not in the source. Two modules, because Template Haskell
-- will not run a splice defined in the module that splices it, which is also
-- why the assertions below can be about names that appear in one file and not
-- the other.
module Hopinion.HieSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.Set as S
import qualified Data.Text as T
import Hopinion.Hie
import Path (Abs, Dir, File, Path, relfile, toFilePath, (</>))
import Path.IO (withSystemTempDir)
import System.Process (CreateProcess (..), proc, readCreateProcess, readProcess)
import Test.Syd

spec :: Spec
spec = do
  -- What the splice is made of. Defined here rather than in the module that
  -- splices it, because a quotation is resolved where it is written and a
  -- splice cannot run code from its own module.
  let generator :: String
      generator =
        unlines
          [ "{-# LANGUAGE TemplateHaskell #-}",
            "module Generator (Widget (..), Gennable, probe, spliceInstance, spliceCall) where",
            "",
            "import Language.Haskell.TH (Dec, Exp, Q)",
            "",
            "data Widget = Widget",
            "",
            "class Gennable a",
            "",
            "probe :: Widget -> ()",
            "probe _ = ()",
            "",
            "spliceInstance :: Q [Dec]",
            "spliceInstance = [d| instance Gennable Widget |]",
            "",
            "spliceCall :: Q Exp",
            "spliceCall = [| probe Widget |]"
          ]

  -- Nothing here names @Gennable@, and nothing here names @probe@ at a
  -- @Widget@. Both are in the compiled module all the same, which is the whole
  -- reason these files are read.
  let fixture :: String
      fixture =
        unlines
          [ "{-# LANGUAGE TemplateHaskell #-}",
            "module Fixture where",
            "",
            "import Generator",
            "",
            "data Written = Written",
            "  deriving (Show)",
            "",
            "written :: Written",
            "written = Written",
            "",
            "$(spliceInstance)",
            "",
            "called :: ()",
            "called = $(spliceCall)",
            "",
            "data Choice = ChoiceYes | ChoiceNo",
            "",
            "chosen :: Choice -> Bool",
            "chosen ChoiceYes = True",
            "chosen _ = False",
            "",
            "type Picked = Choice",
            "",
            "data Box a = Box a",
            "",
            "boxed :: Box Choice -> Bool",
            "boxed (Box ChoiceYes) = True",
            "boxed _ = False",
            "",
            "class Runnable a where",
            "  runnable :: a",
            "",
            "instance Runnable Choice where",
            "  runnable = ChoiceYes",
            "",
            "instance Runnable a => Runnable (Box a) where",
            "  runnable = Box runnable",
            "",
            "run :: Runnable a => () -> a",
            "run () = runnable",
            "",
            "ran :: Choice",
            "ran = run ()",
            "",
            "ranBoxed :: Box Choice",
            "ranBoxed = run ()",
            "",
            "instance Runnable Written where",
            "  runnable = Written",
            "",
            "ranWritten :: ()",
            "ranWritten = const () (run @Written ())",
            "",
            "data Other = Other",
            "",
            "instance Runnable Other where",
            "  runnable = Other",
            "",
            "notRun :: Other",
            "notRun = runnable"
          ]

  -- Compiled by the @ghc@ on the path, which is the one that built this suite,
  -- so the files under test are ones these readers are supposed to be able to
  -- read.
  --
  -- Compiled from inside the directory, and so named relatively, because a
  -- @.hie@ file records the path the compiler was handed and cabal hands
  -- relative ones. Compiling from outside would record an absolute path, which
  -- is a build whose modules 'compiledModuleFile' can tell apart from nothing.
  let withCompiled :: (Path Abs Dir -> IO ()) -> IO ()
      withCompiled act = withSystemTempDir "hopinion-hie" $ \tmp -> do
        writeFile (toFilePath (tmp </> [relfile|Generator.hs|])) generator
        writeFile (toFilePath (tmp </> [relfile|Fixture.hs|])) fixture
        _ <-
          readCreateProcess
            (proc "ghc" ["-v0", "-fwrite-ide-info", "-outputdir", ".", "-hiedir", ".", "-i.", "Fixture.hs"])
              { cwd = Just (toFilePath tmp)
              }
            ""
        act tmp

  let readingCompiled :: Path Abs File -> IO CompiledModule
      readingCompiled path = do
        result <- readCompiledModule path
        case result of
          Left err -> fail (T.unpack (renderArtifactUnreadable err))
          Right compiled -> pure compiled

  let readingInstances :: Path Abs File -> IO [DeclaredInstance]
      readingInstances path = do
        result <- readCompiledInterface path
        case result of
          Left err -> fail (T.unpack (renderArtifactUnreadable err))
          Right interface -> pure (compiledInterfaceInstances interface)

  describe "readCompiledModule" $ do
    -- The met side of an obligation rests on exactly this: two names that
    -- arrived together in one expansion. A module-wide name set would say only
    -- that both occur somewhere in the file.
    it "keeps the names of one splice expansion together" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        compiledModuleName compiled `shouldBe` "Fixture"
        let together names = S.member "probe" names && S.member "Widget" names
        any together (compiledModuleGenerated compiled) `shouldBe` True

    it "does not claim two names arrived together when neither was generated" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        let together names = S.member "written" names && S.member "NeverMentioned" names
        any together (compiledModuleGenerated compiled) `shouldBe` False

    it "records the file it was compiled from, which is what tells two Mains apart" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        -- As GHC was given it, which is why the path this is matched against is
        -- compared by trailing components rather than as text. See
        -- 'Hopinion.Compiled.sameSourceFile'.
        compiledModuleFile compiled `shouldBe` Just [relfile|Fixture.hs|]

    -- A wildcard's type is written nowhere in the source, which is what the
    -- catch-all rule needs it for.
    it "says what type the compiler gave a wildcard" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        compiledModuleTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 21,
              sourceRangeStartColumn = 8,
              sourceRangeEndLine = 21,
              sourceRangeEndColumn = 9
            }
          `shouldBe` Just
            AppliedType
              { appliedTypeConstructor =
                  TypeConstructor
                    { typeConstructorModule = "Fixture",
                      typeConstructorName = "Choice"
                    },
                appliedTypeArguments = []
              }

    it "says what a wildcard's type is applied to" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        compiledModuleTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 29,
              sourceRangeStartColumn = 7,
              sourceRangeEndLine = 29,
              sourceRangeEndColumn = 8
            }
          `shouldBe` Just
            AppliedType
              { appliedTypeConstructor =
                  TypeConstructor
                    { typeConstructorModule = "Fixture",
                      typeConstructorName = "Box"
                    },
                appliedTypeArguments =
                  [ Just
                      TypeConstructor
                        { typeConstructorModule = "Fixture",
                          typeConstructorName = "Choice"
                        }
                  ]
              }

    -- A synonym's type is the synonym, so what it stands for has to be read
    -- off its declaration.
    it "says which type constructor a type names" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        compiledModuleConstructorNamedAt
          compiled
          SourceRange
            { sourceRangeStartLine = 23,
              sourceRangeStartColumn = 15,
              sourceRangeEndLine = 23,
              sourceRangeEndColumn = 21
            }
          `shouldBe` Just
            TypeConstructor
              { typeConstructorModule = "Fixture",
                typeConstructorName = "Choice"
              }

    it "says nothing about a range that is no one piece of code" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        compiledModuleTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 21,
              sourceRangeStartColumn = 6,
              sourceRangeEndLine = 21,
              sourceRangeEndColumn = 9
            }
          `shouldBe` Nothing

    -- Two of the calls do not write the type they are at, and one of the
    -- instances needs another, which is what makes the type hard to read off
    -- the call.
    -- Using the class's method at a type is not a call of the function.
    it "says which types a function is called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        compiledModuleCallTypes compiled "run" ["Runnable"]
          `shouldBe` [ TypeConstructor
                         { typeConstructorModule = "Fixture",
                           typeConstructorName = "Choice"
                         },
                       TypeConstructor
                         { typeConstructorModule = "Fixture",
                           typeConstructorName = "Box"
                         },
                       TypeConstructor
                         { typeConstructorModule = "Fixture",
                           typeConstructorName = "Written"
                         }
                     ]

    it "reports a file that is not a .hie file rather than throwing" $
      withSystemTempDir "hopinion-hie" $ \tmp -> do
        let path = tmp </> [relfile|Fixture.hie|]
        writeFile (toFilePath path) "this is not a hie file"
        result <- readCompiledModule path
        case result of
          Left _ -> pure ()
          Right compiled -> expectationFailure (unwords ["Read a module out of nothing:", T.unpack (compiledModuleName compiled)])

    -- The versions are the first things a .hie file says after its magic
    -- number, so rewriting them is what a file from another compiler looks
    -- like to this one.
    it "names both compilers when another one wrote the file" $
      withCompiled $ \tmp -> do
        let path = toFilePath (tmp </> [relfile|Fixture.hie|])
        written <- BS.readFile path
        let (magic, afterMagic) = BS.splitAt 3 written
        let afterVersion = BS.drop 1 (BS.dropWhile (/= 10) afterMagic)
        let afterCompiler = BS.drop 1 (BS.dropWhile (/= 10) afterVersion)
        BS.writeFile path (BS.concat [magic, "9101\n9.10.1\n", afterCompiler])
        ours <- takeWhile (/= '\n') <$> readProcess "ghc" ["--numeric-version"] ""
        result <- readCompiledModule (tmp </> [relfile|Fixture.hie|])
        case result of
          Left err ->
            renderArtifactUnreadable err
              `shouldBe` T.pack (unwords ["GHC 9.10.1 wrote it, and this build reads what GHC", ours, "writes."])
          Right compiled -> expectationFailure (unwords ["Read a module another compiler wrote:", T.unpack (compiledModuleName compiled)])

  describe "readCompiledInterface" $ do
    -- The made side of an obligation rests on this: an instance that is in the
    -- module and in no source anybody wrote. Nothing in Fixture.hs mentions
    -- Gennable at all.
    it "finds an instance a splice generated" $
      withCompiled $ \tmp -> do
        instances <- readingInstances (tmp </> [relfile|Fixture.hi|])
        DeclaredInstance
          { declaredInstanceClass = "Gennable",
            declaredInstanceClassModule = "Generator",
            declaredInstanceType = "Widget"
          }
          `elem` instances
          `shouldBe` True

    it "finds one the compiler derived, which is also in no source" $
      withCompiled $ \tmp -> do
        instances <- readingInstances (tmp </> [relfile|Fixture.hi|])
        DeclaredInstance
          { declaredInstanceClass = "Show",
            declaredInstanceClassModule = "GHC.Internal.Show",
            declaredInstanceType = "Written"
          }
          `elem` instances
          `shouldBe` True

    it "reports a file that is not an interface rather than throwing" $
      withSystemTempDir "hopinion-hie" $ \tmp -> do
        let path = tmp </> [relfile|Fixture.hi|]
        writeFile (toFilePath path) "this is not an interface"
        result <- readCompiledInterface path
        case result of
          Left _ -> pure ()
          Right interface -> expectationFailure (unwords ["Read instances out of nothing:", show (compiledInterfaceInstances interface)])
