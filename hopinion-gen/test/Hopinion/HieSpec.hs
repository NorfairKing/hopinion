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
import qualified Data.Text.Encoding as TE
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

  -- Calls of constrained functions in the shapes the rules built on these
  -- readers ask about.
  -- A module of its own, so that a rule's shape can be added without moving
  -- what the tests above ask about.
  let calls :: String
      calls =
        unlines
          [ "{-# LANGUAGE TypeApplications #-}",
            "module Calls where",
            "",
            "import qualified Data.List as L",
            "import Data.Word (Word8)",
            "import Fixture (Choice, run)",
            "",
            "converted :: Int -> Double",
            "converted n = fromIntegral n",
            "",
            "appliedTo :: Double",
            "appliedTo = fromIntegral @Int @Double 3",
            "",
            "widened :: Integral a => a -> Integer",
            "widened = fromIntegral",
            "",
            "largest :: Foldable t => t Int -> Int",
            "largest = maximum",
            "",
            "shown :: [Int] -> String",
            "shown = foldMap show",
            "",
            "type Names = [Int]",
            "",
            "joined :: [[Int]] -> Names",
            "joined = foldMap id",
            "",
            "parenthesised :: [Int] -> Int",
            "parenthesised xs = (maximum) xs",
            "",
            "parenthesisedConversion :: Int -> Word8",
            "parenthesisedConversion x = (fromIntegral) x",
            "",
            "parenthesisedApplication :: Int -> Word8",
            "parenthesisedApplication x = (fromIntegral @Int) x",
            "",
            "halved :: Int -> Int",
            "halved x = x `div` 2",
            "",
            "section :: Int -> Int",
            "section = (`div` 2)",
            "",
            "indexed :: [Int] -> Int",
            "indexed xs = xs !! 3",
            "",
            "qualified :: [Int] -> Int",
            "qualified = L.maximum",
            "",
            "largestMaybe :: [Maybe Int] -> Maybe Int",
            "largestMaybe = maximum",
            "",
            "wildcard :: Int -> Word8",
            "wildcard = fromIntegral @_ @Word8",
            "",
            "partly :: Int -> Word8",
            "partly x = fromIntegral @Int x",
            "",
            "callsRun :: Choice",
            "callsRun = (run) ()"
          ]

  -- A module that declares a synonym can have the type it stands for written
  -- as the synonym anywhere in its .hie file, including where the code never
  -- names it.
  let totals :: String
      totals =
        unlines
          [ "module Totals where",
            "",
            "import Data.Monoid (Sum (..))",
            "",
            "type Total = Sum Int",
            "",
            "counted :: [Int] -> Total",
            "counted = foldMap Sum",
            "",
            "plain :: [Int] -> Sum Int",
            "plain = foldMap Sum"
          ]

  -- Code a rule does not ask about by name but whose answers it has to be able
  -- to trust: literals, nested calls, rank-n arguments, a local helper
  -- without a signature, and an instance head.
  let edges :: String
      edges =
        unlines
          [ "{-# LANGUAGE OverloadedStrings #-}",
            "{-# LANGUAGE RankNTypes #-}",
            "module Edges where",
            "",
            "import Control.Monad.ST (runST)",
            "import Data.String (IsString (..))",
            "import Data.Word (Word8)",
            "",
            "newtype Label = Label String",
            "",
            "instance IsString Label where",
            "  fromString = Label",
            "",
            "label :: Label",
            "label = \"hello\"",
            "",
            "byte :: Word8",
            "byte = 200",
            "",
            "nested :: [Int] -> Word8",
            "nested xs = fromIntegral (maximum xs)",
            "",
            "apply :: (forall a. Integral a => a -> Word8) -> Int -> Word8",
            "apply f = f",
            "",
            "applied :: Int -> Word8",
            "applied = apply fromIntegral",
            "",
            "pair :: (Show a, Show b) => a -> b -> String",
            "pair a b = show a ++ show b",
            "",
            "paired :: String",
            "paired = pair (3 :: Int) True",
            "",
            "helped :: [Int] -> Word8",
            "helped xs = helper (length xs)",
            "  where",
            "    helper n = fromIntegral n",
            "",
            "st :: Int -> Word8",
            "st x = runST (pure (fromIntegral x))"
          ]

  -- A .hie file keeps one copy of each type, written however the module
  -- first wrote it, synonyms included, so which of these two the conversions
  -- come back at depends on the compiler and not on the code at the range.
  let synonyms :: String
      synonyms =
        unlines
          [ "module Synonyms where",
            "",
            "import Data.Word (Word8)",
            "",
            "type Byte = Word8",
            "",
            "narrowed :: Int -> Byte",
            "narrowed = fromIntegral",
            "",
            "other :: Int -> Word8",
            "other = fromIntegral"
          ]

  -- A module that mentions the synonym and never the type it stands for.
  let synonymOnly :: String
      synonymOnly =
        unlines
          [ "module SynonymOnly where",
            "",
            "import Data.Word (Word8)",
            "",
            "type Byte = Word8",
            "",
            "narrowed :: Int -> Byte",
            "narrowed = fromIntegral"
          ]

  -- A synonym of a type from another package, whose instance is that
  -- package's.
  let method :: String
      method =
        unlines
          [ "{-# LANGUAGE OverloadedStrings #-}",
            "module Method where",
            "",
            "import Data.ByteString (ByteString)",
            "",
            "type Method = ByteString",
            "",
            "get :: Method",
            "get = \"GET\""
          ]

  -- Evidence that came from no instance a module chose: a superclass of a
  -- constraint, and a coercion; and a dictionary built out of another.
  let instancesSource :: String
      instancesSource =
        unlines
          [ "{-# LANGUAGE DerivingStrategies #-}",
            "{-# LANGUAGE GeneralizedNewtypeDeriving #-}",
            "module Instances where",
            "",
            "import Data.Coerce (coerce)",
            "",
            "newtype Age = Age Int",
            "  deriving newtype (Show)",
            "",
            "sameAs :: Ord a => a -> a -> Bool",
            "sameAs x y = x == y",
            "",
            "c1 :: Age -> Int",
            "c1 = coerce",
            "",
            "shown :: String",
            "shown = show (Just (3 :: Int))"
          ]

  -- A synonym of a wrapper, imported, so that the module using it knows
  -- neither what it stands for nor that it is one.
  let headers :: String
      headers =
        unlines
          [ "module Headers where",
            "",
            "import Data.ByteString (ByteString)",
            "import Data.Functor.Identity (Identity)",
            "",
            "type HeaderName = Identity ByteString"
          ]

  let usesHeaders :: String
      usesHeaders =
        unlines
          [ "{-# LANGUAGE OverloadedStrings #-}",
            "module UsesHeaders where",
            "",
            "import Headers (HeaderName)",
            "",
            "host :: HeaderName",
            "host = \"Host\""
          ]

  -- A function applied in every shape a rule asks for its arguments in.
  -- A module of its own, so that a shape can be added without moving the
  -- code the tests above ask about.
  let declared :: String
      declared =
        unlines
          [ "module Declared where",
            "",
            "import Data.Word (Word8)",
            "",
            "narrow :: Int -> Word8",
            "narrow = fromIntegral",
            "",
            "unsigned = fromIntegral :: Int -> Word8",
            "",
            "polymorphic :: (Integral a) => a -> Word8",
            "polymorphic = fromIntegral",
            "",
            "twoArguments :: Int -> Int -> Int",
            "twoArguments a b = a + b",
            "",
            "local :: [Int] -> [Word8]",
            "local = map byte",
            "  where",
            "    byte :: Int -> Word8",
            "    byte = fromIntegral"
          ]

  let applications :: String
      applications =
        unlines
          [ "{-# LANGUAGE TypeApplications #-}",
            "module Applications where",
            "import qualified GHC.Real as P",
            "prefix :: Int -> Int",
            "prefix n = div n 2",
            "",
            "infixUse :: Int -> Int -> Int",
            "infixUse n e = n `div` 2 ^ e",
            "",
            "rightSection :: Int -> Int",
            "rightSection = (`div` 3)",
            "",
            "leftSection :: Int -> Int",
            "leftSection = (4 `div`)",
            "",
            "parenthesised :: Int -> Int",
            "parenthesised n = (div) n 5",
            "",
            "applied :: Int -> Int",
            "applied n = div @Int n 6",
            "",
            "grouped :: Int -> Int",
            "grouped n = (div n) 7",
            "",
            "partly :: Int -> Int",
            "partly = div 8",
            "",
            "passed :: [Int] -> [Int]",
            "passed = zipWith div [9]",
            "",
            "qualifiedUse :: Int -> Int -> Int",
            "qualifiedUse a b = a `P.div` b",
            "",
            "qualifiedPrefix :: Int -> Int",
            "qualifiedPrefix n = P.div n 10",
            "",
            "dollar :: Int -> Int",
            "dollar n = div n $ 11",
            "",
            "nested :: Int -> Int",
            "nested n = div (div n 2) 3",
            "",
            "chained :: Int -> Int",
            "chained n = n `div` 2 `div` 3",
            "",
            "afterBind :: Maybe Int -> Maybe [Int]",
            "afterBind m = do",
            "  d <- m",
            "  pure $",
            "    map (`div` d) [1]"
          ]

  -- A local variable shadowing a declaration of the same name.
  let variables :: String
      variables =
        unlines
          [ "module Variables where",
            "",
            "size :: Int",
            "size = 4",
            "",
            "shadowed :: Int -> Int",
            "shadowed n =",
            "  let size = 2",
            "   in n `div` size",
            "",
            "outer :: Int -> Int",
            "outer n = n `div` size",
            "",
            "parenthesised :: Int -> Int",
            "parenthesised n = n `div` (size)"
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
        writeFile (toFilePath (tmp </> [relfile|Calls.hs|])) calls
        writeFile (toFilePath (tmp </> [relfile|Totals.hs|])) totals
        writeFile (toFilePath (tmp </> [relfile|Edges.hs|])) edges
        writeFile (toFilePath (tmp </> [relfile|Synonyms.hs|])) synonyms
        writeFile (toFilePath (tmp </> [relfile|SynonymOnly.hs|])) synonymOnly
        writeFile (toFilePath (tmp </> [relfile|Method.hs|])) method
        writeFile (toFilePath (tmp </> [relfile|Instances.hs|])) instancesSource
        writeFile (toFilePath (tmp </> [relfile|Headers.hs|])) headers
        writeFile (toFilePath (tmp </> [relfile|UsesHeaders.hs|])) usesHeaders
        writeFile (toFilePath (tmp </> [relfile|Applications.hs|])) applications
        writeFile (toFilePath (tmp </> [relfile|Declared.hs|])) declared
        writeFile (toFilePath (tmp </> [relfile|Variables.hs|])) variables
        _ <-
          readCreateProcess
            (proc "ghc" ["-v0", "-fwrite-ide-info", "-outputdir", ".", "-hiedir", ".", "-i.", "Fixture.hs", "Calls.hs", "Totals.hs", "Edges.hs", "Synonyms.hs", "SynonymOnly.hs", "Method.hs", "Instances.hs", "Headers.hs", "UsesHeaders.hs", "Applications.hs", "Declared.hs", "Variables.hs"])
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

    -- The compiler records the instance on the parentheses, which start
    -- before the name does.
    it "says which types a function in parentheses is called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleCallTypes compiled "run" ["Runnable"]
          `shouldBe` [ TypeConstructor
                         { typeConstructorModule = "Fixture",
                           typeConstructorName = "Choice"
                         }
                     ]

    -- Parentheses around a call are not parentheses around a function, so
    -- their evidence is not the call's.
    it "says each type a function is called at once when its call is in parentheses" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleCallTypes compiled "pure" ["Applicative"]
          `shouldBe` [ TypeConstructor
                         { typeConstructorModule = "GHC.Internal.ST",
                           typeConstructorName = "ST"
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
        BS.writeFile path (BS.concat [magic, TE.encodeUtf8 "9101\n9.10.1\n", afterCompiler])
        ours <- takeWhile (/= '\n') <$> readProcess "ghc" ["--numeric-version"] ""
        result <- readCompiledModule (tmp </> [relfile|Fixture.hie|])
        case result of
          Left err ->
            renderArtifactUnreadable err
              `shouldBe` T.pack (unwords ["GHC 9.10.1 wrote it, and this build reads what GHC", ours, "writes."])
          Right compiled -> expectationFailure (unwords ["Read a module another compiler wrote:", T.unpack (compiledModuleName compiled)])

  describe "compiledModuleDeclaredTypeAt" $ do
    it "says a signature gives a top-level name a monomorphic function type" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Declared.hie|])
        compiledModuleDeclaredTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 6,
              sourceRangeStartColumn = 1,
              sourceRangeEndLine = 6,
              sourceRangeEndColumn = 7
            }
          `shouldBe` DeclaredTypeMonomorphicFunction

    it "says a signature gives a where-bound name a monomorphic function type" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Declared.hie|])
        compiledModuleDeclaredTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 20,
              sourceRangeStartColumn = 5,
              sourceRangeEndLine = 20,
              sourceRangeEndColumn = 9
            }
          `shouldBe` DeclaredTypeMonomorphicFunction

    -- The compiler gives it a monomorphic type all the same, which is why the
    -- signature is asked for.
    it "says nothing about a name without a signature" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Declared.hie|])
        compiledModuleDeclaredTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 8,
              sourceRangeStartColumn = 1,
              sourceRangeEndLine = 8,
              sourceRangeEndColumn = 9
            }
          `shouldBe` DeclaredTypeOther

    it "says nothing about a polymorphic signature" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Declared.hie|])
        compiledModuleDeclaredTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 11,
              sourceRangeStartColumn = 1,
              sourceRangeEndLine = 11,
              sourceRangeEndColumn = 12
            }
          `shouldBe` DeclaredTypeOther

    it "says nothing about a function of two arguments" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Declared.hie|])
        compiledModuleDeclaredTypeAt
          compiled
          SourceRange
            { sourceRangeStartLine = 14,
              sourceRangeStartColumn = 1,
              sourceRangeEndLine = 14,
              sourceRangeEndColumn = 13
            }
          `shouldBe` DeclaredTypeOther

  describe "compiledModuleNamesAt" $ do
    it "says which module defines a name it was not told the module of" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 9,
              sourceRangeStartColumn = 15,
              sourceRangeEndLine = 9,
              sourceRangeEndColumn = 27
            }
          `shouldBe` [ ResolvedName
                         { resolvedNameModule = "GHC.Internal.Real",
                           resolvedNameName = "fromIntegral"
                         }
                     ]

    it "says which module defines a name of this module" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Fixture.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 61,
              sourceRangeStartColumn = 10,
              sourceRangeEndLine = 61,
              sourceRangeEndColumn = 18
            }
          `shouldBe` [ ResolvedName
                         { resolvedNameModule = "Fixture",
                           resolvedNameName = "runnable"
                         }
                     ]

    it "says nothing about a local variable, which no module defines" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 9,
              sourceRangeStartColumn = 28,
              sourceRangeEndLine = 9,
              sourceRangeEndColumn = 29
            }
          `shouldBe` []

    it "says nothing about a literal at a type it needs no conversion for" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 12,
              sourceRangeStartColumn = 39,
              sourceRangeEndLine = 12,
              sourceRangeEndColumn = 40
            }
          `shouldBe` []

    -- The compiler records the fromInteger it wrapped the literal in as
    -- generated code at the literal's range, which nobody wrote there.
    it "says nothing about a literal the compiler converts" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 38,
              sourceRangeStartColumn = 20,
              sourceRangeEndLine = 38,
              sourceRangeEndColumn = 21
            }
          `shouldBe` []

    it "says which module defines an operator written in backticks" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 38,
              sourceRangeStartColumn = 14,
              sourceRangeEndLine = 38,
              sourceRangeEndColumn = 19
            }
          `shouldBe` [ ResolvedName
                         { resolvedNameModule = "GHC.Internal.Real",
                           resolvedNameName = "div"
                         }
                     ]

    -- After a bind, the compiler keeps no record of the source inside a
    -- section it expanded, only of the code it generated there.
    it "says which module defines an operator in a section after a bind" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 50,
              sourceRangeStartColumn = 10,
              sourceRangeEndLine = 50,
              sourceRangeEndColumn = 15
            }
          `shouldBe` [ ResolvedName
                         { resolvedNameModule = "GHC.Internal.Real",
                           resolvedNameName = "div"
                         }
                     ]

    -- A newtype's derived instance is built by a coercion, whose evidence the
    -- compiler records at the class the deriving clause names.
    it "says only the class a deriving clause names" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Instances.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 8,
              sourceRangeStartColumn = 21,
              sourceRangeEndLine = 8,
              sourceRangeEndColumn = 25
            }
          `shouldBe` [ ResolvedName
                         { resolvedNameModule = "GHC.Internal.Show",
                           resolvedNameName = "Show"
                         }
                     ]

    -- The compiler names the class's dictionary constructor at an instance
    -- head, which the source does not write.
    it "says only the names an instance head writes" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleNamesAt
          compiled
          SourceRange
            { sourceRangeStartLine = 11,
              sourceRangeStartColumn = 10,
              sourceRangeEndLine = 11,
              sourceRangeEndColumn = 24
            }
          `shouldBe` []

  describe "compiledModuleVariableAt" $ do
    it "says where a local variable is bound, rather than what it shadows" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Variables.hie|])
        compiledModuleVariableAt
          compiled
          SourceRange
            { sourceRangeStartLine = 9,
              sourceRangeStartColumn = 15,
              sourceRangeEndLine = 9,
              sourceRangeEndColumn = 19
            }
          `shouldBe` Just
            ( VariableReferenceLocal
                SourceRange
                  { sourceRangeStartLine = 8,
                    sourceRangeStartColumn = 7,
                    sourceRangeEndLine = 8,
                    sourceRangeEndColumn = 11
                  }
            )

    it "says which module defines a variable that is not local" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Variables.hie|])
        compiledModuleVariableAt
          compiled
          SourceRange
            { sourceRangeStartLine = 12,
              sourceRangeStartColumn = 19,
              sourceRangeEndLine = 12,
              sourceRangeEndColumn = 23
            }
          `shouldBe` Just
            ( VariableReferenceDefined
                ResolvedName
                  { resolvedNameModule = "Variables",
                    resolvedNameName = "size"
                  }
            )

    it "says nothing about a variable in parentheses" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Variables.hie|])
        compiledModuleVariableAt
          compiled
          SourceRange
            { sourceRangeStartLine = 15,
              sourceRangeStartColumn = 27,
              sourceRangeEndLine = 15,
              sourceRangeEndColumn = 33
            }
          `shouldBe` Nothing

    it "says nothing about an application" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Variables.hie|])
        compiledModuleVariableAt
          compiled
          SourceRange
            { sourceRangeStartLine = 12,
              sourceRangeStartColumn = 11,
              sourceRangeEndLine = 12,
              sourceRangeEndColumn = 23
            }
          `shouldBe` Nothing

  describe "compiledModuleEvidenceAt" $ do
    let ordClass :: TypeConstructor
        ordClass =
          TypeConstructor
            { typeConstructorModule = "GHC.Classes",
              typeConstructorName = "Ord"
            }
    let monoidClass :: TypeConstructor
        monoidClass =
          TypeConstructor
            { typeConstructorModule = "GHC.Internal.Base",
              typeConstructorName = "Monoid"
            }
    let foldableClass :: TypeConstructor
        foldableClass =
          TypeConstructor
            { typeConstructorModule = "GHC.Internal.Data.Foldable",
              typeConstructorName = "Foldable"
            }
    let numClass :: TypeConstructor
        numClass =
          TypeConstructor
            { typeConstructorModule = "GHC.Internal.Num",
              typeConstructorName = "Num"
            }
    let integralClass :: TypeConstructor
        integralClass =
          TypeConstructor
            { typeConstructorModule = "GHC.Internal.Real",
              typeConstructorName = "Integral"
            }
    let int :: AppliedType
        int =
          AppliedType
            { appliedTypeConstructor =
                TypeConstructor
                  { typeConstructorModule = "GHC.Types",
                    typeConstructorName = "Int"
                  },
              appliedTypeArguments = []
            }
    let double :: AppliedType
        double =
          AppliedType
            { appliedTypeConstructor =
                TypeConstructor
                  { typeConstructorModule = "GHC.Types",
                    typeConstructorName = "Double"
                  },
              appliedTypeArguments = []
            }
    let integer :: AppliedType
        integer =
          AppliedType
            { appliedTypeConstructor =
                TypeConstructor
                  { typeConstructorModule = "GHC.Num.Integer",
                    typeConstructorName = "Integer"
                  },
              appliedTypeArguments = []
            }
    let word8 :: AppliedType
        word8 =
          AppliedType
            { appliedTypeConstructor =
                TypeConstructor
                  { typeConstructorModule = "GHC.Internal.Word",
                    typeConstructorName = "Word8"
                  },
              appliedTypeArguments = []
            }
    -- The list constructor alone, as a Foldable instance is for it.
    let list :: AppliedType
        list =
          AppliedType
            { appliedTypeConstructor =
                TypeConstructor
                  { typeConstructorModule = "GHC.Types",
                    typeConstructorName = "List"
                  },
              appliedTypeArguments = []
            }
    -- A list of what the instance leaves open, as its Monoid instance is for.
    let listOfAny :: AppliedType
        listOfAny =
          AppliedType
            { appliedTypeConstructor =
                TypeConstructor
                  { typeConstructorModule = "GHC.Types",
                    typeConstructorName = "List"
                  },
              appliedTypeArguments = [Nothing]
            }
    let maybeInt :: AppliedType
        maybeInt =
          AppliedType
            { appliedTypeConstructor =
                TypeConstructor
                  { typeConstructorModule = "GHC.Internal.Maybe",
                    typeConstructorName = "Maybe"
                  },
              appliedTypeArguments =
                [ Just
                    TypeConstructor
                      { typeConstructorModule = "GHC.Types",
                        typeConstructorName = "Int"
                      }
                ]
            }

    it "says which instances a function was called at when they are inferred" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 9,
              sourceRangeStartColumn = 15,
              sourceRangeEndLine = 9,
              sourceRangeEndColumn = 27
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Float",
                                   resolvedNameName = "$fNumDouble"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just double
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "says which instances a function was called at when they are written" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 12,
              sourceRangeStartColumn = 13,
              sourceRangeEndLine = 12,
              sourceRangeEndColumn = 25
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Float",
                                   resolvedNameName = "$fNumDouble"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just double
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "does not hand a type argument the instances of the function it is applied to" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 12,
              sourceRangeStartColumn = 27,
              sourceRangeEndLine = 12,
              sourceRangeEndColumn = 30
            }
          `shouldBe` []

    it "says which instances a function was called at when only some of them are written" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 56,
              sourceRangeStartColumn = 12,
              sourceRangeEndLine = 56,
              sourceRangeEndColumn = 24
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just word8
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "says which instances a function was called at when one type is written as a wildcard" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 53,
              sourceRangeStartColumn = 12,
              sourceRangeEndLine = 53,
              sourceRangeEndColumn = 24
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just word8
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "says there is no type to name inside code polymorphic in it" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 15,
              sourceRangeStartColumn = 11,
              sourceRangeEndLine = 15,
              sourceRangeEndColumn = 23
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Num",
                                   resolvedNameName = "$fNumInteger"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just integer
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance = Nothing,
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Nothing
                         }
                     ]

    it "says there is no type to name for a polymorphic container" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 18,
              sourceRangeStartColumn = 11,
              sourceRangeEndLine = 18,
              sourceRangeEndColumn = 18
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = ordClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Classes",
                                   resolvedNameName = "$fOrdInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         },
                       EvidenceUse
                         { evidenceUseClass = foldableClass,
                           evidenceUseInstance = Nothing,
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Nothing
                         }
                     ]

    it "says which instances a qualified name was called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 47,
              sourceRangeStartColumn = 13,
              sourceRangeEndLine = 47,
              sourceRangeEndColumn = 22
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = ordClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Classes",
                                   resolvedNameName = "$fOrdInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         },
                       EvidenceUse
                         { evidenceUseClass = foldableClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.Foldable",
                                   resolvedNameName = "$fFoldableList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just list
                         }
                     ]

    it "says what an instance's type is applied to" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 50,
              sourceRangeStartColumn = 16,
              sourceRangeEndLine = 50,
              sourceRangeEndColumn = 23
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = ordClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Maybe",
                                   resolvedNameName = "$fOrdMaybe"
                                 },
                           evidenceUseBuiltFrom =
                             [ ResolvedName
                                 { resolvedNameModule = "GHC.Classes",
                                   resolvedNameName = "$fOrdInt"
                                 }
                             ],
                           evidenceUseType = Just maybeInt
                         },
                       EvidenceUse
                         { evidenceUseClass = foldableClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.Foldable",
                                   resolvedNameName = "$fFoldableList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just list
                         }
                     ]

    -- The signature writes String, and the instance the compiler chose is the
    -- one for lists, which is what a rule asking about the type means.
    it "sees through a synonym another package defines" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 21,
              sourceRangeStartColumn = 9,
              sourceRangeEndLine = 21,
              sourceRangeEndColumn = 16
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = monoidClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Base",
                                   resolvedNameName = "$fMonoidList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just listOfAny
                         },
                       EvidenceUse
                         { evidenceUseClass = foldableClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.Foldable",
                                   resolvedNameName = "$fFoldableList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just list
                         }
                     ]

    it "sees through a synonym this module defines" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 26,
              sourceRangeStartColumn = 10,
              sourceRangeEndLine = 26,
              sourceRangeEndColumn = 17
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = monoidClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Base",
                                   resolvedNameName = "$fMonoidList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just listOfAny
                         },
                       EvidenceUse
                         { evidenceUseClass = foldableClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.Foldable",
                                   resolvedNameName = "$fFoldableList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just list
                         }
                     ]

    it "sees through a synonym the code at the range never names" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Totals.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 11,
              sourceRangeStartColumn = 9,
              sourceRangeEndLine = 11,
              sourceRangeEndColumn = 16
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = monoidClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.Semigroup.Internal",
                                   resolvedNameName = "$fMonoidSum"
                                 },
                           evidenceUseBuiltFrom =
                             [ ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Num",
                                   resolvedNameName = "$fNumInt"
                                 }
                             ],
                           evidenceUseType =
                             Just
                               AppliedType
                                 { appliedTypeConstructor =
                                     TypeConstructor
                                       { typeConstructorModule = "GHC.Internal.Data.Semigroup.Internal",
                                         typeConstructorName = "Sum"
                                       },
                                   appliedTypeArguments =
                                     [ Just
                                         TypeConstructor
                                           { typeConstructorModule = "GHC.Types",
                                             typeConstructorName = "Int"
                                           }
                                     ]
                                 }
                         },
                       EvidenceUse
                         { evidenceUseClass = foldableClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.Foldable",
                                   resolvedNameName = "$fFoldableList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just list
                         }
                     ]

    -- The compiler records these on the parentheses rather than on the name.
    it "says which instances a function in parentheses was called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 29,
              sourceRangeStartColumn = 21,
              sourceRangeEndLine = 29,
              sourceRangeEndColumn = 28
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = ordClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Classes",
                                   resolvedNameName = "$fOrdInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         },
                       EvidenceUse
                         { evidenceUseClass = foldableClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.Foldable",
                                   resolvedNameName = "$fFoldableList"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just list
                         }
                     ]

    it "says which instances a conversion in parentheses was called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 32,
              sourceRangeStartColumn = 30,
              sourceRangeEndLine = 32,
              sourceRangeEndColumn = 42
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just word8
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "says which instances a type application in parentheses was called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 35,
              sourceRangeStartColumn = 31,
              sourceRangeEndLine = 35,
              sourceRangeEndColumn = 43
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just word8
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    -- The range of an operator written in backticks is the backticks and the
    -- name together, which is the range a parse gives the operator.
    it "says which instances an operator in backticks was called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 38,
              sourceRangeStartColumn = 14,
              sourceRangeEndLine = 38,
              sourceRangeEndColumn = 19
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "says nothing about the name inside the backticks alone" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 38,
              sourceRangeStartColumn = 15,
              sourceRangeEndLine = 38,
              sourceRangeEndColumn = 18
            }
          `shouldBe` []

    it "says which instances an operator in a section was called at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 41,
              sourceRangeStartColumn = 12,
              sourceRangeEndLine = 41,
              sourceRangeEndColumn = 17
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    -- A call stack is an implicit parameter rather than an instance of a
    -- class, so it has no type for an instance to be at.
    it "says nothing about a call stack handed to a function" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Calls.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 44,
              sourceRangeStartColumn = 17,
              sourceRangeEndLine = 44,
              sourceRangeEndColumn = 19
            }
          `shouldBe` []

    it "says which instance a literal was converted with" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 18,
              sourceRangeStartColumn = 8,
              sourceRangeEndLine = 18,
              sourceRangeEndColumn = 11
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just word8
                         }
                     ]

    it "says which instance a string literal was converted with" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 15,
              sourceRangeStartColumn = 9,
              sourceRangeEndLine = 15,
              sourceRangeEndColumn = 16
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Internal.Data.String",
                                 typeConstructorName = "IsString"
                               },
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "Edges",
                                   resolvedNameName = "$fIsStringLabel"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType =
                             Just
                               AppliedType
                                 { appliedTypeConstructor =
                                     TypeConstructor
                                       { typeConstructorModule = "Edges",
                                         typeConstructorName = "Label"
                                       },
                                   appliedTypeArguments = []
                                 }
                         }
                     ]

    it "does not hand a function the instances of a call in its argument" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 21,
              sourceRangeStartColumn = 13,
              sourceRangeEndLine = 21,
              sourceRangeEndColumn = 25
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just word8
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "says each instance once for a function passed where one of rank two is expected" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 27,
              sourceRangeStartColumn = 17,
              sourceRangeEndLine = 27,
              sourceRangeEndColumn = 29
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just word8
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance = Nothing,
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Nothing
                         }
                     ]

    it "orders instances of one class by the instance, and then by the type" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 33,
              sourceRangeStartColumn = 10,
              sourceRangeEndLine = 33,
              sourceRangeEndColumn = 14
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Internal.Show",
                                 typeConstructorName = "Show"
                               },
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Show",
                                   resolvedNameName = "$fShowBool"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType =
                             Just
                               AppliedType
                                 { appliedTypeConstructor =
                                     TypeConstructor
                                       { typeConstructorModule = "GHC.Types",
                                         typeConstructorName = "Bool"
                                       },
                                   appliedTypeArguments = []
                                 }
                         },
                       EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Internal.Show",
                                 typeConstructorName = "Show"
                               },
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Show",
                                   resolvedNameName = "$fShowInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    -- A helper without a signature is generalised over its argument, so the
    -- conversion inside it is at a type variable, and the type it is later
    -- called at is the caller's.
    it "says there is no type to name inside a local helper without a signature" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Edges.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 38,
              sourceRangeStartColumn = 16,
              sourceRangeEndLine = 38,
              sourceRangeEndColumn = 28
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance = Nothing,
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Nothing
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance = Nothing,
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Nothing
                         }
                     ]

    -- Pinned rather than wanted: the module mentions both, and the compiler
    -- writes both as one of them, whichever it met first.
    it "says one type for a conversion written with a synonym and one written without" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Synonyms.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 11,
              sourceRangeStartColumn = 9,
              sourceRangeEndLine = 11,
              sourceRangeEndColumn = 21
            }
          `shouldBe` compiledModuleEvidenceAt
            compiled
            SourceRange
              { sourceRangeStartLine = 8,
                sourceRangeStartColumn = 12,
                sourceRangeEndLine = 8,
                sourceRangeEndColumn = 24
              }

    it "says what a conversion to a synonym is at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|SynonymOnly.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 8,
              sourceRangeStartColumn = 12,
              sourceRangeEndLine = 8,
              sourceRangeEndColumn = 24
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass = numClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Word",
                                   resolvedNameName = "$fNumWord8"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType =
                             Just
                               AppliedType
                                 { appliedTypeConstructor =
                                     TypeConstructor
                                       { typeConstructorModule = "SynonymOnly",
                                         typeConstructorName = "Byte"
                                       },
                                   appliedTypeArguments = []
                                 }
                         },
                       EvidenceUse
                         { evidenceUseClass = integralClass,
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Real",
                                   resolvedNameName = "$fIntegralInt"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    -- The type is the synonym the code wrote, and the instance is the one for
    -- what it stands for, which is what a rule can match on.
    it "says which instance of another package a literal at a synonym was converted with" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Method.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 9,
              sourceRangeStartColumn = 7,
              sourceRangeEndLine = 9,
              sourceRangeEndColumn = 12
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Internal.Data.String",
                                 typeConstructorName = "IsString"
                               },
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "Data.ByteString.Internal.Type",
                                   resolvedNameName = "$fIsStringByteString"
                                 },
                           evidenceUseBuiltFrom = [],
                           evidenceUseType =
                             Just
                               AppliedType
                                 { appliedTypeConstructor =
                                     TypeConstructor
                                       { typeConstructorModule = "Method",
                                         typeConstructorName = "Method"
                                       },
                                   appliedTypeArguments = []
                                 }
                         }
                     ]

    -- Eq is a superclass of the Ord the caller handed over, so it came from
    -- no instance chosen here.
    it "says no instance was chosen for a superclass of a constraint" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Instances.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 11,
              sourceRangeStartColumn = 16,
              sourceRangeEndLine = 11,
              sourceRangeEndColumn = 18
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Classes",
                                 typeConstructorName = "Eq"
                               },
                           evidenceUseInstance = Nothing,
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Nothing
                         }
                     ]

    -- The compiler builds the evidence for a coercion itself.
    it "says no instance was chosen for a coercion" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Instances.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 14,
              sourceRangeStartColumn = 6,
              sourceRangeEndLine = 14,
              sourceRangeEndColumn = 12
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Types",
                                 typeConstructorName = "Coercible"
                               },
                           evidenceUseInstance = Nothing,
                           evidenceUseBuiltFrom = [],
                           evidenceUseType = Just int
                         }
                     ]

    it "says which instances a dictionary was built out of" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Instances.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 17,
              sourceRangeStartColumn = 9,
              sourceRangeEndLine = 17,
              sourceRangeEndColumn = 13
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Internal.Show",
                                 typeConstructorName = "Show"
                               },
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Show",
                                   resolvedNameName = "$fShowMaybe"
                                 },
                           evidenceUseBuiltFrom =
                             [ ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Show",
                                   resolvedNameName = "$fShowInt"
                                 }
                             ],
                           evidenceUseType =
                             Just
                               AppliedType
                                 { appliedTypeConstructor =
                                     TypeConstructor
                                       { typeConstructorModule = "GHC.Internal.Maybe",
                                         typeConstructorName = "Maybe"
                                       },
                                   appliedTypeArguments =
                                     [ Just
                                         TypeConstructor
                                           { typeConstructorModule = "GHC.Types",
                                             typeConstructorName = "Int"
                                           }
                                     ]
                                 }
                         }
                     ]

    -- The module knows neither that the type is a synonym nor what it stands
    -- for, so only the instances say what it is.
    it "says which instance a wrapper's instance was built out of" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|UsesHeaders.hie|])
        compiledModuleEvidenceAt
          compiled
          SourceRange
            { sourceRangeStartLine = 7,
              sourceRangeStartColumn = 8,
              sourceRangeEndLine = 7,
              sourceRangeEndColumn = 14
            }
          `shouldBe` [ EvidenceUse
                         { evidenceUseClass =
                             TypeConstructor
                               { typeConstructorModule = "GHC.Internal.Data.String",
                                 typeConstructorName = "IsString"
                               },
                           evidenceUseInstance =
                             Just
                               ResolvedName
                                 { resolvedNameModule = "GHC.Internal.Data.String",
                                   resolvedNameName = "$fIsStringIdentity"
                                 },
                           evidenceUseBuiltFrom =
                             [ ResolvedName
                                 { resolvedNameModule = "Data.ByteString.Internal.Type",
                                   resolvedNameName = "$fIsStringByteString"
                                 }
                             ],
                           evidenceUseType =
                             Just
                               AppliedType
                                 { appliedTypeConstructor =
                                     TypeConstructor
                                       { typeConstructorModule = "GHC.Internal.Data.Functor.Identity",
                                         typeConstructorName = "Identity"
                                       },
                                   appliedTypeArguments = [Nothing]
                                 }
                         }
                     ]

  describe "compiledModuleArgumentsAt" $ do
    it "finds the arguments of a function applied prefix" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 5,
                sourceRangeStartColumn = 12,
                sourceRangeEndLine = 5,
                sourceRangeEndColumn = 15
              }
          )
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 5,
                           sourceRangeStartColumn = 16,
                           sourceRangeEndLine = 5,
                           sourceRangeEndColumn = 17
                         },
                       SourceRange
                         { sourceRangeStartLine = 5,
                           sourceRangeStartColumn = 18,
                           sourceRangeEndLine = 5,
                           sourceRangeEndColumn = 19
                         }
                     ]

    it "finds the arguments of a function in parentheses" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 17,
                sourceRangeStartColumn = 20,
                sourceRangeEndLine = 17,
                sourceRangeEndColumn = 23
              }
          )
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 17,
                           sourceRangeStartColumn = 25,
                           sourceRangeEndLine = 17,
                           sourceRangeEndColumn = 26
                         },
                       SourceRange
                         { sourceRangeStartLine = 17,
                           sourceRangeStartColumn = 27,
                           sourceRangeEndLine = 17,
                           sourceRangeEndColumn = 28
                         }
                     ]

    it "finds the arguments of a function with a type application" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 20,
                sourceRangeStartColumn = 13,
                sourceRangeEndLine = 20,
                sourceRangeEndColumn = 16
              }
          )
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 20,
                           sourceRangeStartColumn = 22,
                           sourceRangeEndLine = 20,
                           sourceRangeEndColumn = 23
                         },
                       SourceRange
                         { sourceRangeStartLine = 20,
                           sourceRangeStartColumn = 24,
                           sourceRangeEndLine = 20,
                           sourceRangeEndColumn = 25
                         }
                     ]

    it "finds the arguments of a function applied in parentheses and then again" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 23,
                sourceRangeStartColumn = 14,
                sourceRangeEndLine = 23,
                sourceRangeEndColumn = 17
              }
          )
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 23,
                           sourceRangeStartColumn = 18,
                           sourceRangeEndLine = 23,
                           sourceRangeEndColumn = 19
                         },
                       SourceRange
                         { sourceRangeStartLine = 23,
                           sourceRangeStartColumn = 21,
                           sourceRangeEndLine = 23,
                           sourceRangeEndColumn = 22
                         }
                     ]

    it "finds the one argument of a function applied to one" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 26,
                sourceRangeStartColumn = 10,
                sourceRangeEndLine = 26,
                sourceRangeEndColumn = 13
              }
          )
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 26,
                           sourceRangeStartColumn = 14,
                           sourceRangeEndLine = 26,
                           sourceRangeEndColumn = 15
                         }
                     ]

    it "finds no arguments of a function passed to another" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 29,
                sourceRangeStartColumn = 18,
                sourceRangeEndLine = 29,
                sourceRangeEndColumn = 21
              }
          )
          `shouldBe` []

    it "finds the arguments of a qualified function" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 35,
              sourceRangeStartColumn = 21,
              sourceRangeEndLine = 35,
              sourceRangeEndColumn = 26
            }
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 35,
                           sourceRangeStartColumn = 27,
                           sourceRangeEndLine = 35,
                           sourceRangeEndColumn = 28
                         },
                       SourceRange
                         { sourceRangeStartLine = 35,
                           sourceRangeStartColumn = 29,
                           sourceRangeEndLine = 35,
                           sourceRangeEndColumn = 31
                         }
                     ]

    it "finds only the arguments a function is applied to before a dollar" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 38,
              sourceRangeStartColumn = 12,
              sourceRangeEndLine = 38,
              sourceRangeEndColumn = 15
            }
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 38,
                           sourceRangeStartColumn = 16,
                           sourceRangeEndLine = 38,
                           sourceRangeEndColumn = 17
                         }
                     ]

    it "finds a call in parentheses as one argument of the call around it" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 41,
              sourceRangeStartColumn = 12,
              sourceRangeEndLine = 41,
              sourceRangeEndColumn = 15
            }
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 41,
                           sourceRangeStartColumn = 16,
                           sourceRangeEndLine = 41,
                           sourceRangeEndColumn = 25
                         },
                       SourceRange
                         { sourceRangeStartLine = 41,
                           sourceRangeStartColumn = 26,
                           sourceRangeEndLine = 41,
                           sourceRangeEndColumn = 27
                         }
                     ]

    it "finds the arguments of a call that is an argument" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 41,
              sourceRangeStartColumn = 17,
              sourceRangeEndLine = 41,
              sourceRangeEndColumn = 20
            }
          `shouldBe` [ SourceRange
                         { sourceRangeStartLine = 41,
                           sourceRangeStartColumn = 21,
                           sourceRangeEndLine = 41,
                           sourceRangeEndColumn = 22
                         },
                       SourceRange
                         { sourceRangeStartLine = 41,
                           sourceRangeStartColumn = 23,
                           sourceRangeEndLine = 41,
                           sourceRangeEndColumn = 24
                         }
                     ]

    it "finds no arguments at a range no code is written at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleArgumentsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 44,
              sourceRangeStartColumn = 14,
              sourceRangeEndLine = 44,
              sourceRangeEndColumn = 21
            }
          `shouldBe` []

  describe "compiledModuleOperandsAt" $ do
    -- The parser nests an infix chain to the left whatever the fixities;
    -- the compiler regroups it, and the right operand of div is 2 ^ e.
    it "finds the operands of an operator as the compiler grouped them" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleOperandsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 8,
                sourceRangeStartColumn = 18,
                sourceRangeEndLine = 8,
                sourceRangeEndColumn = 23
              }
          )
          `shouldBe` Operands
            { operandsLeft =
                Just
                  SourceRange
                    { sourceRangeStartLine = 8,
                      sourceRangeStartColumn = 16,
                      sourceRangeEndLine = 8,
                      sourceRangeEndColumn = 17
                    },
              operandsRight =
                Just
                  SourceRange
                    { sourceRangeStartLine = 8,
                      sourceRangeStartColumn = 24,
                      sourceRangeEndLine = 8,
                      sourceRangeEndColumn = 29
                    }
            }

    it "finds only the right operand of a right section" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleOperandsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 11,
                sourceRangeStartColumn = 17,
                sourceRangeEndLine = 11,
                sourceRangeEndColumn = 22
              }
          )
          `shouldBe` Operands
            { operandsLeft =
                Nothing,
              operandsRight =
                Just
                  SourceRange
                    { sourceRangeStartLine = 11,
                      sourceRangeStartColumn = 23,
                      sourceRangeEndLine = 11,
                      sourceRangeEndColumn = 24
                    }
            }

    it "finds the right operand of a right section after a bind" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleOperandsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 50,
              sourceRangeStartColumn = 10,
              sourceRangeEndLine = 50,
              sourceRangeEndColumn = 15
            }
          `shouldBe` Operands
            { operandsLeft =
                Nothing,
              operandsRight =
                Just
                  SourceRange
                    { sourceRangeStartLine = 50,
                      sourceRangeStartColumn = 16,
                      sourceRangeEndLine = 50,
                      sourceRangeEndColumn = 17
                    }
            }

    it "finds only the left operand of a left section" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleOperandsAt
          compiled
          ( SourceRange
              { sourceRangeStartLine = 14,
                sourceRangeStartColumn = 18,
                sourceRangeEndLine = 14,
                sourceRangeEndColumn = 23
              }
          )
          `shouldBe` Operands
            { operandsLeft =
                Just
                  SourceRange
                    { sourceRangeStartLine = 14,
                      sourceRangeStartColumn = 16,
                      sourceRangeEndLine = 14,
                      sourceRangeEndColumn = 17
                    },
              operandsRight =
                Nothing
            }

    it "finds the operands of a qualified operator in backticks" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleOperandsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 32,
              sourceRangeStartColumn = 22,
              sourceRangeEndLine = 32,
              sourceRangeEndColumn = 29
            }
          `shouldBe` Operands
            { operandsLeft =
                Just
                  SourceRange
                    { sourceRangeStartLine = 32,
                      sourceRangeStartColumn = 20,
                      sourceRangeEndLine = 32,
                      sourceRangeEndColumn = 21
                    },
              operandsRight =
                Just
                  SourceRange
                    { sourceRangeStartLine = 32,
                      sourceRangeStartColumn = 30,
                      sourceRangeEndLine = 32,
                      sourceRangeEndColumn = 31
                    }
            }

    it "finds the operands of the second operator of a chain" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleOperandsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 44,
              sourceRangeStartColumn = 23,
              sourceRangeEndLine = 44,
              sourceRangeEndColumn = 28
            }
          `shouldBe` Operands
            { operandsLeft =
                Just
                  SourceRange
                    { sourceRangeStartLine = 44,
                      sourceRangeStartColumn = 13,
                      sourceRangeEndLine = 44,
                      sourceRangeEndColumn = 22
                    },
              operandsRight =
                Just
                  SourceRange
                    { sourceRangeStartLine = 44,
                      sourceRangeStartColumn = 29,
                      sourceRangeEndLine = 44,
                      sourceRangeEndColumn = 30
                    }
            }

    it "finds no operands at a range no code is written at" $
      withCompiled $ \tmp -> do
        compiled <- readingCompiled (tmp </> [relfile|Applications.hie|])
        compiledModuleOperandsAt
          compiled
          SourceRange
            { sourceRangeStartLine = 44,
              sourceRangeStartColumn = 14,
              sourceRangeEndLine = 44,
              sourceRangeEndColumn = 21
            }
          `shouldBe` Operands
            { operandsLeft =
                Nothing,
              operandsRight =
                Nothing
            }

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
