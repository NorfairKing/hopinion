{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Hopinion.ProjectSpec (spec) where

import Control.Monad (forM, forM_)
import qualified Data.ByteString as BS
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hopinion.Compiled (MissingArtifacts (..))
import Hopinion.Facts.Name (ComponentName (..), DeclName (..), ModuleKey (..), PackageName (..))
import Hopinion.Facts.Place (ModuleRef (..))
import Hopinion.Project
import Hopinion.Report
import Hopinion.Report.Render (sourcesForReport, writeReportTo)
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Run (HieDirectories (..), runPackageCommand, runProjectCommand)
import Hopinion.TestUtils (checkBuilt, packagesIn, withArtifacts)
import Path (Dir, Path, Rel, parseRelDir, reldir, relfile, toFilePath, (</>))
import Path.IO (ignoringAbsence, listDirRel, makeAbsolute, removeFile, withSystemTempDir)
import System.Process (readProcess)
import Test.Syd

spec :: Spec
spec = do
  let resourceDir :: Path Rel Dir
      resourceDir = [reldir|test_resources/Project|]

  -- A source root over a directory, resolved against the working directory the
  -- suite runs in, which is the package directory.
  let rootAt :: Path Rel Dir -> IO SourceRoot
      rootAt dir = do
        absDir <- makeAbsolute dir
        pure
          SourceRoot
            { sourceRootDir = absDir,
              sourceRootPrefix = Nothing
            }

  -- These follow how GHC reads the flag, since GHC is what decides which
  -- module the .hie file is named after and which function runs.
  describe "entryPointOf" $ do
    it "starts in Main.main without -main-is" $
      entryPointOf ["-Wall", "-threaded"]
        `shouldBe` EntryPoint
          { entryPointModule = ModuleKey "Main",
            entryPointFunction = DeclName "main"
          }

    it "starts in main of a module named by -main-is" $
      entryPointOf ["-main-is", "App.Tool"]
        `shouldBe` EntryPoint
          { entryPointModule = ModuleKey "App.Tool",
            entryPointFunction = DeclName "main"
          }

    it "starts in a function of a module named by -main-is" $
      entryPointOf ["-main-is", "App.Tool.realMain"]
        `shouldBe` EntryPoint
          { entryPointModule = ModuleKey "App.Tool",
            entryPointFunction = DeclName "realMain"
          }

    it "starts in a function of Main named by -main-is" $
      entryPointOf ["-main-is", "realMain"]
        `shouldBe` EntryPoint
          { entryPointModule = ModuleKey "Main",
            entryPointFunction = DeclName "realMain"
          }

    it "takes the last -main-is, as GHC does" $
      entryPointOf ["-main-is", "First", "-O2", "-main-is", "Second"]
        `shouldBe` EntryPoint
          { entryPointModule = ModuleKey "Second",
            entryPointFunction = DeclName "main"
          }

  it "has a project for each way a package can be given something it cannot read or a build can leave out, and one for what it declares as data" $ do
    (dirs, files) <- listDirRel resourceDir
    files `shouldBe` []
    sort dirs
      `shouldBe` [ [reldir|absent-module|],
                   [reldir|absent-source-dir|],
                   [reldir|detailed-suite|],
                   [reldir|extra-source-glob|],
                   [reldir|named-main|],
                   [reldir|same-module-in-two-packages|],
                   [reldir|same-path-in-two-packages|],
                   [reldir|uncompiled-module-a-package-rule-reads|],
                   [reldir|uncompiled-module-using-head|]
                 ]

  -- A detailed suite names its entry point in test-module and nowhere else, so
  -- reading only other-modules would leave every rule blind to it.
  it "reads a detailed suite's test-module as one of its modules" $ do
    root <- rootAt (resourceDir </> [reldir|detailed-suite|])
    result <- readPackageIn root (sourceRootDir root </> [reldir|thing|])
    fmap (map componentModelDeclaredModules . packageModelComponents) result
      `shouldBe` Right [[ModuleKey "Helper", ModuleKey "Tests"]]

  -- With -main-is, an executable's main file may be any module, and GHC writes
  -- its .hie file under that module's name. Expecting Main there would make
  -- the component look uncovered, however complete the build.
  it "names a main-is module by the -main-is flag" $ do
    root <- rootAt (resourceDir </> [reldir|named-main|])
    result <- readPackageIn root (sourceRootDir root </> [reldir|thing|])
    fmap (map componentModelDeclaredModules . packageModelComponents) result
      `shouldBe` Right [[ModuleKey "Thing"], [ModuleKey "Tool"]]

  it "finds a build covering a main-is module named by the -main-is flag" $ do
    report <- checkBuilt shippedRules =<< rootAt (resourceDir </> [reldir|named-main|])
    report `shouldBe` mempty

  -- The directory a command is pointed at may not be there, which is a mistake
  -- in whatever named it. It has to be a complaint rather than an exception for
  -- the reason every other one does: a producing command that dies has written
  -- no report, and producing one always succeeds.
  it "says so when the package directory is not there, rather than throwing" $ do
    root <- rootAt resourceDir
    let dir = sourceRootDir root </> [reldir|no-such-directory|]
    result <- readPackageIn root dir
    fmap packageModelName result `shouldBe` Left (DiscoveryErrorNoDirectoryAt dir)

  it "carries that into the report rather than killing the run" $
    withSystemTempDir "hopinion-absent" $ \tmp -> do
      root <- rootAt resourceDir
      let dir = sourceRootDir root </> [reldir|no-such-directory|]
      report <- runPackageCommand shippedRules (HieDirectories (pure tmp)) root dir (tmp </> [reldir|out|])
      [t | ComplaintFailure t <- unComplaints report]
        `shouldBe` [FailurePackageUnreadable (renderDiscoveryError (DiscoveryErrorNoDirectoryAt dir))]

  -- A cabal file may declare a source directory that is not there, and sydtest
  -- does. Walking it for unclaimed modules must be an empty answer rather than
  -- an exception, which would kill the run.
  it "reads a package whose cabal file declares a source directory that is not there" $ do
    let dir = resourceDir </> [reldir|absent-source-dir|]
    report <- checkBuilt shippedRules =<< rootAt dir
    report `shouldBe` mempty

  -- What extra-source-files declares is data, file by file: a glob over a
  -- source directory says which of its files are data, not that the whole
  -- directory is.
  it "leaves out of the unclaimed modules exactly the files extra-source-files declares" $ do
    root <- rootAt (resourceDir </> [reldir|extra-source-glob|])
    let dir = sourceRootDir root </> [reldir|thing|]
    result <- readPackageIn root dir
    case result of
      Left err -> expectationFailure (show err)
      Right pm -> do
        unclaimed <- unclaimedSourceFiles pm
        unclaimed `shouldBe` [dir </> [relfile|src/Unlisted.hs|]]

  -- Absent input is an error, never an empty set.
  --
  -- A module the cabal file declares and the tree does not have would otherwise
  -- vanish from the index, and every project rule would then reason over an
  -- instance table with a hole in it and find nothing wrong.
  it "fails when a declared module is missing from the tree, naming it" $ do
    let dir = resourceDir </> [reldir|absent-module|]
    report <- checkBuilt shippedRules =<< rootAt dir
    [t | ComplaintFailure t <- unComplaints report]
      `shouldBe` [ FailureFactsIncomplete
                     ( StoreProblemPackageDoesNotCover
                         (PackageName "thing")
                         ModuleRef
                           { moduleRefModule = ModuleKey "Vanished",
                             moduleRefComponent = ComponentName "lib"
                           }
                     )
                 ]

  -- A package rule can ask what the build wrote down about any module of its
  -- package, so the package phase checks every one of them before running any.
  -- With a complete build a package rule finds something in this package, so a
  -- report holding only the failure is no package rule having run.
  it "runs no package rule and names a module the build did not compile" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-a-package-rule-reads|])
    packages <- packagesIn root
    reports <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      mapM_ (\tree -> ignoringAbsence (removeFile (tree </> [relfile|Thing.hie|]))) trees
      forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        runPackageCommand shippedRules hie root (packageModelDir pm) out
    reports
      `shouldBe` [ failureComplaints
                     [FailureArtifactAbsent [relfile|thing/src/Thing.hs|] MissingArtifactsHie]
                 ]

  -- HsNoPartialListFunctions asks the .hie file of exactly the modules that
  -- use a name spelled like a partial function, and this one does.
  -- A rule reading a file the build did not write would have thrown, so a
  -- report holding only the failure is the phase having checked first.
  it "runs no package rule over a module using head that the build did not compile" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-using-head|])
    packages <- packagesIn root
    reports <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      mapM_ (\tree -> ignoringAbsence (removeFile (tree </> [relfile|Thing.hie|]))) trees
      forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        runPackageCommand shippedRules hie root (packageModelDir pm) out
    reports
      `shouldBe` [ failureComplaints
                     [FailureArtifactAbsent [relfile|thing/src/Thing.hs|] MissingArtifactsHie]
                 ]

  -- The two files have different fixes when only one is missing, so the
  -- failure says which.
  it "runs no package rule and names the interface the build did not write" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-a-package-rule-reads|])
    packages <- packagesIn root
    reports <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      mapM_ (\tree -> ignoringAbsence (removeFile (tree </> [relfile|Thing.hi|]))) trees
      forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        runPackageCommand shippedRules hie root (packageModelDir pm) out
    reports
      `shouldBe` [ failureComplaints
                     [FailureArtifactAbsent [relfile|thing/src/Thing.hs|] MissingArtifactsHi]
                 ]

  -- The versions are the first things a .hie file says after its magic number,
  -- so rewriting them is what a file from another compiler looks like to this
  -- one.
  it "runs no package rule and says why a .hie file another compiler wrote cannot be used" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-a-package-rule-reads|])
    packages <- packagesIn root
    ours <- takeWhile (/= '\n') <$> readProcess "ghc" ["--numeric-version"] ""
    (reports, trees) <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      forM_ trees $ \tree -> do
        let file = toFilePath (tree </> [relfile|Thing.hie|])
        written <- BS.readFile file
        let (magic, afterMagic) = BS.splitAt 3 written
        let afterVersion = BS.drop 1 (BS.dropWhile (/= 10) afterMagic)
        let afterCompiler = BS.drop 1 (BS.dropWhile (/= 10) afterVersion)
        BS.writeFile file (BS.concat [magic, TE.encodeUtf8 "9101\n9.10.1\n", afterCompiler])
      reports <- forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        runPackageCommand shippedRules hie root (packageModelDir pm) out
      pure (reports, trees)
    reports
      `shouldBe` [ failureComplaints
                     [ FailureArtifactsRefused
                         ( T.pack
                             ( unlines
                                 ( "The build's .hie and .hi files have to answer for every module this run read, and those for Thing from thing/src/Thing.hs cannot be used:"
                                     : [ concat ["  ", toFilePath (tree </> [relfile|Thing.hie|]), " is there and this build of hopinion cannot read it: GHC 9.10.1 wrote it, and this build reads what GHC ", ours, " writes."]
                                       | tree <- NE.toList trees
                                       ]
                                 )
                             )
                         )
                     ]
                 ]

  -- The project phase checks every module of every package before any project
  -- rule runs, whatever the package phase made of the build it was given.
  it "says why a .hie file another compiler wrote cannot be used before any project rule runs" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-a-package-rule-reads|])
    packages <- packagesIn root
    ours <- takeWhile (/= '\n') <$> readProcess "ghc" ["--numeric-version"] ""
    (packageReports, report, trees) <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      packageReports <- forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        packageReport <- runPackageCommand shippedRules hie root (packageModelDir pm) out
        (sources, _) <- sourcesForReport [root] packageReport
        writeReportTo shippedRules out sources packageReport
        pure (out, packageReport)
      forM_ trees $ \tree -> do
        let file = toFilePath (tree </> [relfile|Thing.hie|])
        written <- BS.readFile file
        let (magic, afterMagic) = BS.splitAt 3 written
        let afterVersion = BS.drop 1 (BS.dropWhile (/= 10) afterMagic)
        let afterCompiler = BS.drop 1 (BS.dropWhile (/= 10) afterVersion)
        BS.writeFile file (BS.concat [magic, TE.encodeUtf8 "9101\n9.10.1\n", afterCompiler])
      report <-
        runProjectCommand
          shippedRules
          hie
          (map fst packageReports)
          (map (unPackageName . packageModelName) packages)
          (tmp </> [reldir|project|])
      pure (map snd packageReports, report, trees)
    report
      `shouldBe` mconcat packageReports
        <> failureComplaints
          [ FailureArtifactsRefused
              ( T.pack
                  ( unlines
                      ( "The build's .hie and .hi files have to answer for every module this run read, and those for Thing from thing/src/Thing.hs cannot be used:"
                          : [ concat ["  ", toFilePath (tree </> [relfile|Thing.hie|]), " is there and this build of hopinion cannot read it: GHC 9.10.1 wrote it, and this build reads what GHC ", ours, " writes."]
                            | tree <- NE.toList trees
                            ]
                      )
                  )
              )
          ]

  -- Both phases check the build and both report what they find, so a module
  -- the build left out is said by each.
  -- That the project phase gets that far is the package's facts having been
  -- written though its rules were not run.
  it "names a module the build did not compile in the package and the project report" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-a-package-rule-reads|])
    packages <- packagesIn root
    report <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      mapM_ (\tree -> ignoringAbsence (removeFile (tree </> [relfile|Thing.hie|]))) trees
      outputs <- forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        packageReport <- runPackageCommand shippedRules hie root (packageModelDir pm) out
        (sources, _) <- sourcesForReport [root] packageReport
        writeReportTo shippedRules out sources packageReport
        pure out
      runProjectCommand
        shippedRules
        hie
        outputs
        (map (unPackageName . packageModelName) packages)
        (tmp </> [reldir|project|])
    report
      `shouldBe` failureComplaints
        [ FailureArtifactAbsent [relfile|thing/src/Thing.hs|] MissingArtifactsHie,
          FailureArtifactAbsent [relfile|thing/src/Thing.hs|] MissingArtifactsHie
        ]

  it "names the interface the build did not write in the package and the project report" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-a-package-rule-reads|])
    packages <- packagesIn root
    report <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      mapM_ (\tree -> ignoringAbsence (removeFile (tree </> [relfile|Thing.hi|]))) trees
      outputs <- forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        packageReport <- runPackageCommand shippedRules hie root (packageModelDir pm) out
        (sources, _) <- sourcesForReport [root] packageReport
        writeReportTo shippedRules out sources packageReport
        pure out
      runProjectCommand
        shippedRules
        hie
        outputs
        (map (unPackageName . packageModelName) packages)
        (tmp </> [reldir|project|])
    report
      `shouldBe` failureComplaints
        [ FailureArtifactAbsent [relfile|thing/src/Thing.hs|] MissingArtifactsHi,
          FailureArtifactAbsent [relfile|thing/src/Thing.hs|] MissingArtifactsHi
        ]

  -- The same for a module whose .hie file is there and cannot be read.
  it "says why a module's .hie file cannot be read in the package and the project report" $ do
    root <- rootAt (resourceDir </> [reldir|uncompiled-module-a-package-rule-reads|])
    packages <- packagesIn root
    (report, trees) <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      mapM_ (\tree -> writeFile (toFilePath (tree </> [relfile|Thing.hie|])) "garbage") trees
      outputs <- forM packages $ \pm -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        packageReport <- runPackageCommand shippedRules hie root (packageModelDir pm) out
        (sources, _) <- sourcesForReport [root] packageReport
        writeReportTo shippedRules out sources packageReport
        pure out
      report <-
        runProjectCommand
          shippedRules
          hie
          outputs
          (map (unPackageName . packageModelName) packages)
          (tmp </> [reldir|project|])
      pure (report, trees)
    let refused =
          FailureArtifactsRefused
            ( T.pack
                ( unlines
                    ( "The build's .hie and .hi files have to answer for every module this run read, and those for Thing from thing/src/Thing.hs cannot be used:"
                        : [ concat ["  ", toFilePath (tree </> [relfile|Thing.hie|]), " is there and this build of hopinion cannot read it: Data.Binary.getPrim: end of file"]
                          | tree <- NE.toList trees
                          ]
                    )
                )
            )
    report `shouldBe` failureComplaints [refused, refused]

  -- A package command is given only its own package's build, and the project
  -- command every package's, so the two can find different things wrong with
  -- one module, and each says what it found.
  it "names a module from each phase when the project looks in more directories than its package" $ do
    root <- rootAt (resourceDir </> [reldir|same-module-in-two-packages|])
    packages <- packagesIn root
    (report, trees) <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      writeFile (toFilePath (NE.head trees </> [relfile|Foo.hie|])) "garbage"
      outputs <- forM (zip packages (NE.toList trees)) $ \(pm, tree) -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        packageReport <- runPackageCommand shippedRules (HieDirectories (tree :| [])) root (packageModelDir pm) out
        (sources, _) <- sourcesForReport [root] packageReport
        writeReportTo shippedRules out sources packageReport
        pure out
      report <-
        runProjectCommand
          shippedRules
          hie
          outputs
          (map (unPackageName . packageModelName) packages)
          (tmp </> [reldir|project|])
      pure (report, trees)
    let header = "The build's .hie and .hi files have to answer for every module this run read, and those for Foo from alpha/src/Foo.hs cannot be used:"
    let unreadableHere = concat ["  ", toFilePath (NE.head trees </> [relfile|Foo.hie|]), " is there and this build of hopinion cannot read it: Data.Binary.getPrim: end of file"]
    let fromBeta = concat ["  ", toFilePath (NE.last trees </> [relfile|Foo.hie|]), " is there and was compiled from lib/Foo.hs rather than alpha/src/Foo.hs"]
    report
      `shouldBe` failureComplaints
        [ FailureArtifactsRefused (T.pack (unlines [header, unreadableHere])),
          FailureArtifactsRefused (T.pack (unlines [header, unreadableHere, fromBeta]))
        ]

  -- Two packages with a module at the same package-relative path, and the
  -- project phase looking in both packages' directories, which can answer one
  -- package's module with the other's file (issue #77).
  -- The package phase sees only its own package's build, so it is the one that
  -- can say this module's file cannot be used, and the run has to fail on it.
  it "fails the run for a module the project phase can answer from another package's file" $ do
    root <- rootAt (resourceDir </> [reldir|same-path-in-two-packages|])
    packages <- packagesIn root
    (report, trees) <- withArtifacts packages $ \hie@(HieDirectories trees) -> withSystemTempDir "hopinion-outputs" $ \tmp -> do
      let beta = NE.last trees
      writeFile (toFilePath (beta </> [relfile|Foo.hie|])) "garbage"
      outputs <- forM (zip packages (NE.toList trees)) $ \(pm, tree) -> do
        out <- (tmp </>) . ([reldir|packages|] </>) <$> parseRelDir (T.unpack (unPackageName (packageModelName pm)))
        packageReport <- runPackageCommand shippedRules (HieDirectories (tree :| [])) root (packageModelDir pm) out
        (sources, _) <- sourcesForReport [root] packageReport
        writeReportTo shippedRules out sources packageReport
        pure out
      report <-
        runProjectCommand
          shippedRules
          hie
          outputs
          (map (unPackageName . packageModelName) packages)
          (tmp </> [reldir|project|])
      pure (report, trees)
    report
      `shouldBe` failureComplaints
        [ FailureArtifactsRefused
            ( T.pack
                ( unlines
                    [ "The build's .hie and .hi files have to answer for every module this run read, and those for Foo from beta/src/Foo.hs cannot be used:",
                      concat ["  ", toFilePath (NE.last trees </> [relfile|Foo.hie|]), " is there and this build of hopinion cannot read it: Data.Binary.getPrim: end of file"]
                    ]
                )
            )
        ]
