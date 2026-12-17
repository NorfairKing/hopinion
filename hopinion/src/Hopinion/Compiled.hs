{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Finding what a compiler wrote down about the modules under check.
--
-- The reading itself is in @hopinion-hie@, which is version-locked to a
-- compiler and therefore kept at arm's length. This is the part that decides
-- which file belongs to which module, what a missing one means, and when to go
-- and look.
module Hopinion.Compiled
  ( HieDirectories (..),
    CompiledModules,
    MissingArtifacts (..),
    renderMissingArtifacts,
    ArtifactProblem (..),
    UnusableArtifacts (..),
    renderUnusableArtifacts,
    compiledModulesFor,
    compiledModulesEach,
    artifactProblems,
    uncoveredModules,
    compiledModuleOf,
    compiledInterfaceOf,
    declaredInstancesOf,
    couldGenerateUseOf,
    sameSourceFile,
    sourceRangeOfSpan,
  )
where

import Autodocodec (Autodocodec (..), HasCodec (..), stringConstCodec)
import Control.Exception (throwIO)
import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity (Validity)
import GHC.Generics (Generic)
import Hopinion.Facts.Name
import Hopinion.Facts.Place (Position (..), Span (..))
import Hopinion.Hie
  ( CompiledInterface,
    CompiledModule,
    DeclaredInstance,
    SourceRange (..),
    compiledInterfaceInstances,
    compiledModuleFile,
    compiledModuleGenerated,
    compiledModuleName,
    readCompiledInterface,
    readCompiledModule,
    renderArtifactUnreadable,
  )
import Hopinion.Numeric (wordToIntClamped)
import Path (Abs, Dir, File, Path, Rel, addExtension, dirname, filename, parent, toFilePath, (</>))
import Path.IO (forgivingAbsence, getModificationTime)
import UnliftIO.Memoize (Memoized, memoizeMVar, runMemoized)

-- | Where a build collected its @.hie@ output.
--
-- Never empty, because hopinion only runs over code a build compiled.
-- Giving them is a promise that they account for every module read, which
-- 'artifactProblems' holds the run to.
newtype HieDirectories = HieDirectories (NonEmpty (Path Abs Dir))

-- | What a build has to say about the modules of one scope, read the first time
-- anything asks.
--
-- Memoised, with @unliftio@'s, so each file is read at most once however many
-- ask, and the read 'artifactProblems' makes before a phase's rules run is the
-- one every rule is then handed.
-- So a phase keeps the decoded files of every module it checked until it ends,
-- about half a megabyte a module.
--
-- Keyed by file, because a module name is not an identity: a package with four
-- test suites has four modules called @Main@.
newtype CompiledModules = CompiledModules (Map (Path Rel File) ModuleArtifacts)

-- | What a build left about one module, and what it takes to go and get it.
--
-- Two files, read separately, because a module asked one is rarely asked the
-- other: what it names is in its @.hie@ file, what it declares is in its
-- interface.
--
-- Finding the interface means reading the @.hie@ file, since that is what says
-- which directory holds this module. So the interface is found through the
-- same memoised read rather than a second one.
data ModuleArtifacts = ModuleArtifacts
  { moduleArtifactsKey :: !ModuleKey,
    -- | Per module rather than per scope, so that combining two scopes never
    -- has to decide whose directories a module is looked for in.
    moduleArtifactsDirs :: !HieDirectories,
    moduleArtifactsCompiled :: !(Memoized (Answer (Path Abs Dir, CompiledModule))),
    moduleArtifactsInterface :: !(Memoized (Answer CompiledInterface))
  }

-- | Three answers, not two: a file that is not there and a file that is there
-- and cannot be used have different fixes, and reporting the second as the
-- first sends a reader looking for a file they are standing on.
data Answer a
  = Answered !a
  | -- | Nothing at any of the paths a build would have written to.
    AnswerNothingThere
  | -- | Something at one of them, and why it did not answer: written by a
    -- different compiler, or about a different module.
    AnswerUnusable ![Text]

-- | Which of the two files a build writes for a module are in none of the
-- directories.
--
-- Three constructors rather than a list of files, so that "neither" is said
-- one way and no file is said twice.
data MissingArtifacts
  = -- | The @.hie@ file, which says what the module names.
    MissingArtifactsHie
  | -- | The @.hi@ interface, which says what the module declares.
    MissingArtifactsHi
  | MissingArtifactsBoth
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec MissingArtifacts)

instance Validity MissingArtifacts

instance HasCodec MissingArtifacts where
  codec =
    stringConstCodec
      ( (MissingArtifactsHie, ".hie")
          :| [(MissingArtifactsHi, ".hi"), (MissingArtifactsBoth, "both")]
      )

renderMissingArtifacts :: MissingArtifacts -> Text
renderMissingArtifacts = \case
  MissingArtifactsHie -> "No .hie file"
  MissingArtifactsHi -> "No .hi file"
  MissingArtifactsBoth -> "No .hie file and no .hi file"

-- | Why a build that was given cannot answer for a module it promised to
-- cover.
--
-- Two, for the reason 'Answer' has three: a module the build left out and a
-- module whose files are there and cannot be used have different fixes.
data ArtifactProblem
  = -- | Its @.hie@ file or its interface is in none of the directories.
    ArtifactProblemAbsent !(Path Rel File) !MissingArtifacts
  | ArtifactProblemUnusable !UnusableArtifacts
  deriving stock (Show, Eq)

-- | A module whose files are where a build writes them and do not answer for
-- it, with what was wrong with each one found.
data UnusableArtifacts = UnusableArtifacts
  { unusableArtifactsModule :: !ModuleKey,
    unusableArtifactsPath :: !(Path Rel File),
    unusableArtifactsReasons :: !(NonEmpty Text)
  }
  deriving stock (Show, Eq)

-- | Said as a run's failure, which names the directories looked in and so is
-- rendered rather than typed.
renderUnusableArtifacts :: UnusableArtifacts -> Text
renderUnusableArtifacts u =
  T.pack
    ( unlines
        ( unwords
            [ "Unusable .hie or .hi files for",
              T.unpack (unModuleKey (unusableArtifactsModule u)),
              concat ["(", T.unpack (relPathText (unusableArtifactsPath u)), "):"]
            ]
            : [concat ["  ", T.unpack why] | why <- NE.toList (unusableArtifactsReasons u)]
        )
    )

-- | Every one of these modules, ready to be asked about and not yet looked for.
--
-- Named by key and by file: the key alone does not identify a module, and the
-- file alone does not say where the compiler put its answer.
--
-- Only modules read as Haskell belong here. A preprocessor's output has no
-- source this tool saw, so a build is not held to answering for it.
compiledModulesFor :: HieDirectories -> [(ModuleKey, Path Rel File)] -> IO CompiledModules
compiledModulesFor dirs mks = compiledModulesEach [(dirs, mk, rp) | (mk, rp) <- mks]

-- | Every one of these modules, each looked for only in its own directories.
--
-- Each module's own, because GHC records a module's source relative to its
-- package: two packages with a module at @src\/Foo.hs@ write files
-- 'sameSourceFile' cannot tell apart.
-- Which directory a file is in is then the only thing that says which package
-- wrote it, so a module is looked for only where its own package was built.
compiledModulesEach :: [(HieDirectories, ModuleKey, Path Rel File)] -> IO CompiledModules
compiledModulesEach mks = do
  entries <- traverse artifactsFor mks
  pure (CompiledModules (M.fromList entries))
  where
    artifactsFor (dirs, mk, rp) = do
      compiled <- memoizeMVar (lookUp dirs mk rp)
      interface <- memoizeMVar (runMemoized compiled >>= lookUpInterface dirs mk rp)
      pure
        ( rp,
          ModuleArtifacts
            { moduleArtifactsKey = mk,
              moduleArtifactsDirs = dirs,
              moduleArtifactsCompiled = compiled,
              moduleArtifactsInterface = interface
            }
        )

-- | Every module the build cannot answer for, found before any rule asks, so
-- that a phase that reads build output can say so and run none of its rules.
--
-- Every module rather than the ones some rule turns out to ask about: a rule
-- told nothing about a module reads it exactly like a module with nothing to
-- say, and a rule has no third answer to give.
--
-- Read rather than looked for, because a file can be there and still not
-- answer: another compiler wrote it, or it is another component's @Main@.
-- The reads are the memoised ones, so what this costs over leaving them to
-- the rules is the modules no rule asks about.
artifactProblems :: CompiledModules -> IO [ArtifactProblem]
artifactProblems compiled@(CompiledModules byFile) = do
  uncovered <- uncoveredModules compiled
  let absent = S.fromList (map fst uncovered)
  unusable <-
    traverse
      (uncurry unusableArtifactsOf)
      [(rp, artifacts) | (rp, artifacts) <- M.toList byFile, not (S.member rp absent)]
  pure (map (uncurry ArtifactProblemAbsent) uncovered ++ map ArtifactProblemUnusable (catMaybes unusable))

-- | Why a module whose files are both somewhere does not answer, if it does
-- not.
--
-- The interface only once the @.hie@ file answers, because finding the
-- interface means reading that, and would give its reasons again.
unusableArtifactsOf :: Path Rel File -> ModuleArtifacts -> IO (Maybe UnusableArtifacts)
unusableArtifactsOf rp artifacts = do
  let dirs = moduleArtifactsDirs artifacts
  names <- runMemoized (moduleArtifactsCompiled artifacts)
  reasons <- case names of
    Answered _ -> whyUnanswered dirs <$> runMemoized (moduleArtifactsInterface artifacts)
    AnswerNothingThere -> pure (whyUnanswered dirs names)
    AnswerUnusable _ -> pure (whyUnanswered dirs names)
  pure $ do
    neReasons <- NE.nonEmpty reasons
    pure
      UnusableArtifacts
        { unusableArtifactsModule = moduleArtifactsKey artifacts,
          unusableArtifactsPath = rp,
          unusableArtifactsReasons = neReasons
        }

-- | What was found at each place a module's file should have been, or nothing
-- when it answered.
whyUnanswered :: HieDirectories -> Answer a -> [Text]
whyUnanswered (HieDirectories dirs) = \case
  Answered _ -> []
  AnswerNothingThere -> [T.pack (unwords ["nothing at", toFilePath d]) | d <- NE.toList dirs]
  AnswerUnusable whys -> whys

-- | Every module the build promised to account for and did not, with which of
-- its files are in none of the directories.
--
-- An artifact tree missing a module is indistinguishable at the point of use
-- from no artifacts at all, so a build that covers less than it was read from
-- is a failure rather than a quieter check.
--
-- Both files, since a module missing either is a module some question cannot be
-- answered about. Asked of the file system rather than of the files, which is
-- what tells a module the build left out from one whose files are there and
-- cannot be used.
uncoveredModules :: CompiledModules -> IO [(Path Rel File, MissingArtifacts)]
uncoveredModules (CompiledModules byFile) = do
  let missingFrom :: (Path Rel File, ModuleArtifacts) -> IO (Maybe (Path Rel File, MissingArtifacts))
      missingFrom (rp, artifacts) = do
        let dirs = moduleArtifactsDirs artifacts
        let mk = moduleArtifactsKey artifacts
        names <- anyDirectoryHolds dirs (artifactFileOf ".hie" mk)
        declarations <- anyDirectoryHolds dirs (artifactFileOf ".hi" mk)
        pure $
          (,) rp <$> case (names, declarations) of
            (True, True) -> Nothing
            (False, True) -> Just MissingArtifactsHie
            (True, False) -> Just MissingArtifactsHi
            (False, False) -> Just MissingArtifactsBoth
  catMaybes <$> traverse missingFrom (M.toList byFile)

-- | Whether a build wrote this file anywhere it was told to look.
--
-- A stat rather than a read, which is what keeps 'uncoveredModules' cheap, and
-- 'forgivingAbsence' rather than @doesFileExist@ so that absence arrives the way
-- every other absence in this tool does.
anyDirectoryHolds :: HieDirectories -> Maybe (Path Rel File) -> IO Bool
anyDirectoryHolds _ Nothing = pure False
anyDirectoryHolds (HieDirectories dirs) (Just relative) =
  any isJust <$> traverse (\d -> forgivingAbsence (getModificationTime (d </> relative))) (NE.toList dirs)

-- | Where a module's file is, by the layout the compiler writes: @A.B.C@ is
-- @A\/B\/C.hie@ or @A\/B\/C.hi@ under one of the directories.
artifactFileOf :: String -> ModuleKey -> Maybe (Path Rel File)
artifactFileOf extension mk =
  moduleFileOf mk >>= addExtension extension

-- | This module's @.hie@ file, read the first time anything asks.
compiledModuleOf :: Path Rel File -> CompiledModules -> IO CompiledModule
compiledModuleOf rp cm = answerFor rp cm (fmap (answerMap snd) . runMemoized . moduleArtifactsCompiled)

-- | This module's @.hi@ interface, read the first time anything asks.
compiledInterfaceOf :: Path Rel File -> CompiledModules -> IO CompiledInterface
compiledInterfaceOf rp cm = answerFor rp cm (runMemoized . moduleArtifactsInterface)

-- | Every instance this module declares, which is what makes generated code
-- answerable.
--
-- A @.hie@ file says which names an expansion mentioned, never which class went
-- with which type. An interface says what the module ended up declaring,
-- generated or not, which is the question an obligation's made side asks.
declaredInstancesOf :: Path Rel File -> CompiledModules -> IO [DeclaredInstance]
declaredInstancesOf rp cm = compiledInterfaceInstances <$> compiledInterfaceOf rp cm

answerMap :: (a -> b) -> Answer a -> Answer b
answerMap f = \case
  Answered a -> Answered (f a)
  AnswerNothingThere -> AnswerNothingThere
  AnswerUnusable whys -> AnswerUnusable whys

-- | Asking, which is what reads the file, the first time anything asks.
--
-- Thrown rather than returned whenever there is no answer, because neither way
-- of getting here is something a report can be made of.
-- A phase runs 'artifactProblems' before any rule, and the answers are
-- memoised, so a module it was handed that does not answer was let through by
-- a phase that skipped the check.
-- A module it was not handed can only be asked about by a rule that found the
-- file somewhere other than in the modules it was run over.
-- Both are mistakes in the code, which is what an exception is for.
answerFor :: Path Rel File -> CompiledModules -> (ModuleArtifacts -> IO (Answer a)) -> IO a
answerFor rp (CompiledModules byFile) ask =
  let unchecked :: [Text] -> IO a
      unchecked whys =
        throwIO
          ( userError
              ( unlines
                  ( unwords
                      [ "Bug: a rule read the unusable build output of",
                        concat [T.unpack (relPathText rp), ":"]
                      ]
                      : [concat ["  ", T.unpack why] | why <- whys]
                  )
              )
          )
   in case M.lookup rp byFile of
        Nothing ->
          throwIO
            ( userError
                ( unwords
                    [ "Bug: a rule asked about",
                      T.unpack (relPathText rp),
                      "which this run did not read."
                    ]
                )
            )
        Just artifacts -> do
          found <- ask artifacts
          case found of
            Answered answer -> pure answer
            AnswerNothingThere -> unchecked (whyUnanswered (moduleArtifactsDirs artifacts) found)
            AnswerUnusable whys -> unchecked whys

-- | Whether code this module generates could be a use of one name at another,
-- which is what a call with a type application is.
--
-- Two names in a module are not two names in one place: a test that mentions
-- @T@ and another that calls @genValidSpec@ say nothing about
-- @genValidSpec \@T@. So this asks whether any single expansion names both.
couldGenerateUseOf :: Text -> Text -> Path Rel File -> CompiledModules -> IO Bool
couldGenerateUseOf caller callee rp compiled = do
  c <- compiledModuleOf rp compiled
  pure $ any (\names -> S.member caller names && S.member callee names) (compiledModuleGenerated c)

-- | Whether a @.hie@ file's source is the file a module was read from.
--
-- By trailing path components, because the two are relative to different
-- things: GHC records the path cabal handed it, relative to the package, and a
-- module here is named relative to the repository.
-- So this tells apart the components of one package, never two packages,
-- which 'compiledModulesEach' keeps apart by directory.
--
-- Two components at least. @Main.hs@ ends the path of every component with a
-- @main-is@, so a bare file name would let one test suite's compiled module be
-- read as another's, and an empty path agrees with everything. A build handing
-- the compiler absolute paths therefore matches nothing, which is safe.
sameSourceFile :: Maybe (Path Rel File) -> Path Rel File -> Bool
sameSourceFile compiled rp = case compiled of
  Nothing -> False
  Just file -> case (componentsBackwards file, componentsBackwards rp) of
    (theirs@(_ : _ : _), ours@(_ : _ : _)) -> and (zipWith (==) theirs ours)
    _ -> False

-- | The components of a path, its file's name first.
componentsBackwards :: Path Rel File -> [String]
componentsBackwards file =
  let dirsBackwards :: Path Rel Dir -> [String]
      dirsBackwards dir
        -- The parent of the directory a relative path starts from is itself.
        | parent dir == dir = []
        | otherwise = toFilePath (dirname dir) : dirsBackwards (parent dir)
   in toFilePath (filename file) : dirsBackwards (parent file)

-- | The first directory holding this module's file, where holding it means the
-- file is about this module and about the source it was read from.
--
-- Both, because neither is enough: a file's path says which module it should
-- be about rather than which it is, and a @Main.hie@ belongs to whichever
-- component wrote it.
--
-- Why a file that is there did not answer is kept rather than discarded: a
-- @.hie@ file this build cannot parse is the expected failure, and the reason
-- is what says which compiler wrote it.
lookUp :: HieDirectories -> ModuleKey -> Path Rel File -> IO (Answer (Path Abs Dir, CompiledModule))
lookUp (HieDirectories dirs) mk rp = case artifactFileOf ".hie" mk of
  Nothing -> pure AnswerNothingThere
  Just relative -> go relative [] (NE.toList dirs)
  where
    go :: Path Rel File -> [Text] -> [Path Abs Dir] -> IO (Answer (Path Abs Dir, CompiledModule))
    go _ whys [] = pure (if null whys then AnswerNothingThere else AnswerUnusable (reverse whys))
    -- Read rather than asked about and then read: a file that is there for the
    -- question and gone for the read would be an exception out of a rule.
    go relative whys (d : rest) = do
      let file = d </> relative
      let path = toFilePath file
      result <- forgivingAbsence (readCompiledModule file)
      case result of
        Nothing -> go relative whys rest
        Just read' ->
          case read' of
            Left err -> go relative (unreadable file (renderArtifactUnreadable err) : whys) rest
            Right compiled
              | compiledModuleName compiled /= unModuleKey mk ->
                  go relative (aboutAnother path (compiledModuleName compiled) : whys) rest
              | not (sameSourceFile (compiledModuleFile compiled) rp) ->
                  go relative (fromAnother path (compiledModuleFile compiled) : whys) rest
              | otherwise -> pure (Answered (d, compiled))

    aboutAnother path name =
      T.pack (unwords [path, "is about", concat [T.unpack name, ","], "not", T.unpack (unModuleKey mk)])

    fromAnother path file =
      T.pack
        ( unwords
            [ path,
              "was compiled from",
              concat [maybe "an unknown file" toFilePath file, ","],
              "not",
              T.unpack (relPathText rp)
            ]
        )

-- | The interface beside the @.hie@ file, in the same tree, for the same module.
--
-- Which tree is decided by the @.hie@ file rather than by the interface,
-- because an interface carries no source path and so cannot say which of two
-- components' modules called @Main@ it belongs to. The @.hie@ file can, so it
-- picks the directory and the interface is read from the one it picked.
--
-- A directory whose @.hie@ file answers and whose interface is not there is
-- passed over for the next one that answers, because 'uncoveredModules' counts
-- an interface in any directory, and a module it lets through has to be one a
-- rule can be given.
-- The first answer is the memoised one, so this reads each later @.hie@ file
-- at most once and the first not again.
lookUpInterface :: HieDirectories -> ModuleKey -> Path Rel File -> Answer (Path Abs Dir, CompiledModule) -> IO (Answer CompiledInterface)
lookUpInterface (HieDirectories dirs) mk rp = go []
  where
    go :: [Text] -> Answer (Path Abs Dir, CompiledModule) -> IO (Answer CompiledInterface)
    go whys = \case
      AnswerNothingThere -> pure (if null whys then AnswerNothingThere else AnswerUnusable whys)
      AnswerUnusable theirs -> pure (AnswerUnusable (whys ++ theirs))
      Answered (d, _) -> do
        here <- interfaceIn d
        case here of
          Answered interface -> pure (Answered interface)
          AnswerNothingThere -> pure AnswerNothingThere
          AnswerUnusable theirs -> do
            later <- case NE.nonEmpty (drop 1 (NE.dropWhile (/= d) dirs)) of
              Nothing -> pure AnswerNothingThere
              Just rest -> lookUp (HieDirectories rest) mk rp
            go (whys ++ theirs) later

    interfaceIn :: Path Abs Dir -> IO (Answer CompiledInterface)
    interfaceIn d = case artifactFileOf ".hi" mk of
      Nothing -> pure AnswerNothingThere
      Just relative -> do
        let file = d </> relative
        result <- forgivingAbsence (readCompiledInterface file)
        pure $ case result of
          -- Unusable rather than nothing there, because this directory is the
          -- one that does hold this module: saying nothing would report the
          -- module as nowhere, when its interface was not written beside its
          -- names.
          Nothing -> AnswerUnusable [T.pack (unwords [toFilePath file, "is missing beside its .hie file"])]
          Just (Left err) -> AnswerUnusable [unreadable file (renderArtifactUnreadable err)]
          Just (Right interface) -> Answered interface

unreadable :: Path Abs File -> Text -> Text
unreadable file err =
  T.pack (unwords [toFilePath file, "is unreadable:", T.unpack err])

-- | Where a span of the source is, the way a compiled module is asked about it.
sourceRangeOfSpan :: Span -> SourceRange
sourceRangeOfSpan sp =
  SourceRange
    { sourceRangeStartLine = wordToIntClamped (positionLine (spanStart sp)),
      sourceRangeStartColumn = wordToIntClamped (positionCol (spanStart sp)),
      sourceRangeEndLine = wordToIntClamped (positionLine (spanEnd sp)),
      sourceRangeEndColumn = wordToIntClamped (positionCol (spanEnd sp))
    }
