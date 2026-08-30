{-# LANGUAGE OverloadedStrings #-}

-- | Finding what a compiler wrote down about the modules under check.
--
-- The reading itself is in @hopinion-hie@, which is version-locked to a
-- compiler and therefore kept at arm's length. This is the part that decides
-- which file belongs to which module, what a missing one means, and when to go
-- and look.
module Hopinion.Compiled
  ( HieDirectories (..),
    noHieDirectories,
    CompiledModules,
    ArtifactProblem (..),
    compiledModulesFor,
    uncoveredModules,
    answeredCount,
    compiledModuleOf,
    declaredInstancesOf,
    couldGenerateUseOf,
    sameSourceFile,
  )
where

import Control.Exception (Exception, throwIO)
import Control.Monad (filterM)
import Data.List (nub)
import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Deferred
import Hopinion.Facts
import Hopinion.Hie (readCompiledModule, readDeclaredInstances)
import System.Directory (doesFileExist)
import System.FilePath (joinPath, splitDirectories, (<.>), (</>))

-- | Where a build collected its @.hie@ output.
--
-- Empty means no build was involved, which is what the module command and a run
-- over a tree nobody compiled have. Every question a rule would have asked then
-- goes unanswered and the rule decides what to do about that.
--
-- Non-empty is a promise, and 'uncoveredModules' is what holds it to that: these
-- directories account for every module read. Only Nix has to be able to run this
-- tool, and the builders it ships always pass them.
newtype HieDirectories = HieDirectories [FilePath]
  deriving (Show, Eq)

instance Semigroup HieDirectories where
  HieDirectories a <> HieDirectories b = HieDirectories (nub (a ++ b))

instance Monoid HieDirectories where
  mempty = noHieDirectories

noHieDirectories :: HieDirectories
noHieDirectories = HieDirectories []

-- | What a build has to say about the modules of one scope, none of it read.
--
-- Deferred rather than read, because most modules generate no code, most rules
-- ask nothing about the ones that do, and a @.hie@ file is large enough that
-- reading one costs more than parsing the module did. A run that read every
-- module's would spend more time on files nothing looks at than on all of its
-- own work, and which of them are worth reading is not knowable in advance,
-- since it is the rules that decide.
--
-- By file, because a module name is not an identity: a package with four test
-- suites has four modules called @Main@, and keying these by name would leave
-- one of them standing in for the others. The name is kept alongside because it
-- is what says where to look.
--
-- Opaque, because the two ways of having nothing to say about a module are one
-- answer and nothing should be able to tell them apart: the module belongs to
-- another scope, or nothing could be read for it.
data CompiledModules = CompiledModules
  { compiledModulesDirs :: !HieDirectories,
    compiledModulesByFile :: !(Map RelPath ModuleArtifacts)
  }

-- | What a build left about one module, and what it takes to go and get it.
--
-- Two files answer two questions and are read separately, because most modules
-- are asked neither and a module asked one is rarely asked the other: what a
-- module names is in its @.hie@ file, and what a module declares is in its
-- interface.
data ModuleArtifacts = ModuleArtifacts
  { moduleArtifactsKey :: !ModuleKey,
    moduleArtifactsCompiled :: !(Deferred (Answer CompiledModule)),
    moduleArtifactsDeclared :: !(Deferred (Answer [DeclaredInstance]))
  }

-- | What looking for one module's artifact found, which is three things and not
-- two. A file that is not there and a file that is there and cannot be used are
-- different failures with different fixes, and reporting the second as the
-- first sends a reader looking for a file they are standing on.
data Answer a
  = Answered !a
  | -- | Nothing at any of the paths a build would have written to.
    NothingThere
  | -- | Something at one of them, and why it did not answer: written by a
    -- different compiler, or about a different module than the one being asked
    -- about, which is what a merged tree of two components' @Main@ leaves.
    Unusable ![Text]

-- | A build was given and could not answer for a module it promised to cover.
--
-- Its own type rather than a 'userError' so that the command layer can catch
-- exactly this and turn it into a complaint. A run that dies here dies before it
-- has written its report, and a producing command whose report does not survive
-- is the failure the producing-and-judging split exists to prevent.
newtype ArtifactProblem = ArtifactProblem Text
  deriving (Show, Eq)

instance Exception ArtifactProblem

-- | A project scope is every package's, so these combine. Combining shares what
-- is deferred rather than deferring again, which is what keeps one module one
-- read however many scopes hold it.
instance Semigroup CompiledModules where
  a <> b =
    CompiledModules
      { compiledModulesDirs = compiledModulesDirs a <> compiledModulesDirs b,
        compiledModulesByFile = M.union (compiledModulesByFile a) (compiledModulesByFile b)
      }

instance Monoid CompiledModules where
  mempty = CompiledModules {compiledModulesDirs = mempty, compiledModulesByFile = M.empty}

-- | Every one of these modules, ready to be asked about and not yet looked for.
--
-- A module is named by its key and by the file it came from, because the key
-- alone does not identify it and the file alone does not say where the compiler
-- would have put its answer.
--
-- Only modules that were read as Haskell belong here. A module a preprocessor
-- generates has no source this tool saw, so a build's answer about it is not
-- something to hold the build to.
compiledModulesFor :: HieDirectories -> [(ModuleKey, RelPath)] -> IO CompiledModules
compiledModulesFor dirs mks = do
  entries <- traverse artifactsFor mks
  pure
    CompiledModules
      { compiledModulesDirs = dirs,
        compiledModulesByFile = M.fromList entries
      }
  where
    artifactsFor (mk, rp) = do
      compiled <- defer (lookUp dirs mk rp)
      declared <- defer (lookUpInterface dirs mk rp)
      pure
        ( rp,
          ModuleArtifacts
            { moduleArtifactsKey = mk,
              moduleArtifactsCompiled = compiled,
              moduleArtifactsDeclared = declared
            }
        )

-- | Every module the build promised to account for and did not.
--
-- Nothing is promised when no directory was given, which is the run that has no
-- build behind it. Given one, this is the assertion that it is complete, and it
-- exists because an artifact tree that misses a module is indistinguishable at
-- the point of use from a run with no artifacts at all: both say nothing, and a
-- rule told nothing about a module answers about it from the source alone.
-- Every silent hole this tool has had cost a false answer before anyone noticed
-- it, so a build that covers less than it was read from is a failure rather
-- than a quieter check.
--
-- Three ways it has actually happened: a package set that does not compile test
-- code, so the components where an obligation is met are missing wholesale; a
-- collection rooted where the compiler wrote rather than where a module's own
-- path starts; and two components whose modules are both called @Main@ merged
-- into one tree, where one file has to stand for both.
--
-- Asked of the file system rather than of the files, so this stays a stat per
-- module and the reading stays deferred to the rules that want it.
-- Both files, because both are asked for and a module missing either is a
-- module some question cannot be answered about.
uncoveredModules :: CompiledModules -> IO [RelPath]
uncoveredModules cm = case compiledModulesDirs cm of
  HieDirectories [] -> pure []
  dirs ->
    map fst
      <$> filterM
        (\(_, artifacts) -> not <$> covered dirs (moduleArtifactsKey artifacts))
        (M.toList (compiledModulesByFile cm))
  where
    covered dirs mk = do
      names <- anyDirectoryHolds dirs (artifactFileOf "hie" mk)
      declarations <- anyDirectoryHolds dirs (artifactFileOf "hi" mk)
      pure (names && declarations)

-- | How many modules a build answered for, which is every module here when a
-- build was given and none when one was not.
--
-- Takes what is uncovered rather than asking again, because the caller has just
-- asked and the answer is a stat per module: coverage is required, so what is
-- not uncovered is covered.
answeredCount :: CompiledModules -> [RelPath] -> IO Int
answeredCount cm uncovered = case compiledModulesDirs cm of
  HieDirectories [] -> pure 0
  _ -> pure (M.size (compiledModulesByFile cm) - length uncovered)

anyDirectoryHolds :: HieDirectories -> FilePath -> IO Bool
anyDirectoryHolds (HieDirectories dirs) relative =
  or <$> traverse (\d -> doesFileExist (d </> relative)) dirs

-- | Where a module's file is, by the layout the compiler writes: @A.B.C@ is
-- @A\/B\/C.hie@ or @A\/B\/C.hi@ under one of the directories.
artifactFileOf :: String -> ModuleKey -> FilePath
artifactFileOf extension mk =
  joinPath (map T.unpack (T.splitOn "." (moduleKeyText mk))) <.> extension

compiledModuleOf :: RelPath -> CompiledModules -> IO (Maybe CompiledModule)
compiledModuleOf rp cm = answerFor rp cm moduleArtifactsCompiled

-- | Every instance this module declares, which is what makes generated code
-- answerable rather than unknowable.
--
-- A @.hie@ file says which names a splice's expansion mentioned and never which
-- class went with which type. An interface says what the module ended up
-- declaring, generated or not, which is the whole question an obligation's made
-- side asks. So this is the same read, one file over.
declaredInstancesOf :: RelPath -> CompiledModules -> IO (Maybe [DeclaredInstance])
declaredInstancesOf rp cm = answerFor rp cm moduleArtifactsDeclared

-- | Asking, which is what reads the file, the first time anything asks.
--
-- A module of another scope is not here at all, and that is an answer: nothing
-- is known about it and nothing was promised. A module that is here and whose
-- file cannot be found is the other thing entirely, since a build said it would
-- be, so that fails loudly rather than passing for ignorance.
answerFor :: RelPath -> CompiledModules -> (ModuleArtifacts -> Deferred (Answer a)) -> IO (Maybe a)
answerFor rp cm which = case M.lookup rp (compiledModulesByFile cm) of
  Nothing -> pure Nothing
  Just artifacts -> do
    found <- demand (which artifacts)
    case (found, compiledModulesDirs cm) of
      (Answered answer, _) -> pure (Just answer)
      (_, HieDirectories []) -> pure Nothing
      (NothingThere, HieDirectories dirs) ->
        promisedButAbsent (moduleArtifactsKey artifacts) rp ["nothing at " ++ d | d <- dirs]
      (Unusable whys, HieDirectories _) ->
        promisedButAbsent (moduleArtifactsKey artifacts) rp (map T.unpack whys)

-- | The build promised this module and did not answer for it, said with what
-- was actually found at each place it should have been.
--
-- Thrown rather than returned, because the caller is a rule and a rule has no
-- third answer to give: it says there is something to fix or there is not, and
-- "the build did not answer" is neither. The command layer catches this and
-- makes it a complaint, which is where the tool says what it could not tell.
promisedButAbsent :: ModuleKey -> RelPath -> [String] -> IO a
promisedButAbsent mk rp whys =
  throwIO
    ( ArtifactProblem
        ( T.pack
            ( unlines
                ( unwords
                    [ "A build's .hie files were given, so every module has to be covered by them, but",
                      T.unpack (moduleKeyText mk),
                      "from",
                      T.unpack (relPathText rp),
                      "is not. A rule asked what that module's code generates and would have been",
                      "told nothing, which reads exactly like a module that generates nothing."
                    ]
                    : map ("  " ++) whys
                )
            )
        )
    )

-- | Whether code this module generates could be a use of one name at another,
-- which is what a call with a type application is.
--
-- Two names in the module are not two names in the same place, and a call is
-- about the place: a test module that mentions @T@ in one test and calls
-- @genValidSpec@ in another has said nothing about @genValidSpec \@T@. So this
-- asks whether any single expansion names both, which is the strongest thing a
-- file that forgets the shape of generated code can be asked.
--
-- Nothing known is not the same as nothing there, so a module no build spoke
-- for could have generated anything.
couldGenerateUseOf :: Text -> Text -> RelPath -> CompiledModules -> IO Bool
couldGenerateUseOf caller callee rp compiled = do
  found <- compiledModuleOf rp compiled
  pure $ case found of
    Nothing -> True
    Just c -> any (\names -> S.member caller names && S.member callee names) (compiledModuleGenerated c)

-- | Whether a @.hie@ file's source is the file a module was read from.
--
-- Compared by trailing path components, because the two are relative to
-- different things: GHC records the path it was handed, which cabal makes
-- relative to the package, and a module here is named relative to the
-- repository. So they must agree as far back as the shorter one goes.
--
-- Two components at least, and that is the whole point of the function. A file
-- name on its own is not an identity: @Main.hs@ ends the path of every
-- component that has a @main-is@, so accepting it would let one test suite's
-- compiled module be read as another's, which is what this exists to prevent.
-- An empty path is not an identity either, and agreeing about nothing used to
-- read as agreement, because every pair of an empty list agrees.
--
-- A build that hands the compiler an absolute path therefore matches nothing,
-- since the directory it built in has no relation to the repository. Under the
-- builders this tool ships, cabal always compiles a package's own modules by a
-- path relative to that package, so there are always at least two.
sameSourceFile :: FilePath -> RelPath -> Bool
sameSourceFile compiled rp =
  case (backwards compiled, backwards (T.unpack (relPathText rp))) of
    (theirs@(_ : _ : _), ours@(_ : _ : _)) -> and (zipWith (==) theirs ours)
    _ -> False
  where
    backwards = reverse . filter (/= ".") . splitDirectories

-- | The first directory holding this module's file, where holding it means the
-- file is about this module and about the source it was read from.
--
-- Both are checked because neither is enough. A tree written for another package
-- may hold a file at the same path, and a @Main.hie@ belongs to whichever
-- component the compiler wrote it for, so a package with two of them needs two
-- trees and the one that matches is the answer.
--
-- A file another compiler wrote cannot be read at all, and that is not this
-- module's business either: the caller learns the module was not found, and
-- 'compiledModuleOf' decides what that means.
-- | Why a file that is there did not answer, kept rather than discarded. A
-- @.hie@ file this build of the reader cannot parse is the expected failure and
-- the one whose reason a person needs: it means the compiler that wrote it and
-- the compiler that built this tool are not the same one.
lookUp :: HieDirectories -> ModuleKey -> RelPath -> IO (Answer CompiledModule)
lookUp (HieDirectories dirs) mk rp = go [] dirs
  where
    go :: [Text] -> [FilePath] -> IO (Answer CompiledModule)
    go whys [] = pure (if null whys then NothingThere else Unusable (reverse whys))
    go whys (d : rest) = do
      let path = d </> artifactFileOf "hie" mk
      exists <- doesFileExist path
      if not exists
        then go whys rest
        else do
          result <- readCompiledModule path
          case result of
            Left err -> go (unreadable path err : whys) rest
            Right compiled
              | compiledModuleName compiled /= moduleKeyText mk ->
                  go (aboutAnother path (compiledModuleName compiled) : whys) rest
              | not (sameSourceFile (compiledModuleFile compiled) rp) ->
                  go (fromAnother path (compiledModuleFile compiled) : whys) rest
              | otherwise -> pure (Answered compiled)

    unreadable path err =
      T.pack (unwords [path, "is there and this build of hopinion cannot read it:", T.unpack err])

    aboutAnother path name =
      T.pack (unwords [path, "is there and is about", T.unpack name, "rather than", T.unpack (moduleKeyText mk)])

    fromAnother path file =
      T.pack (unwords [path, "is there and was compiled from", file, "rather than", T.unpack (relPathText rp)])

-- | The interface beside the @.hie@ file, in the same tree, for the same module.
--
-- Which tree is decided by the @.hie@ file rather than by the interface,
-- because an interface carries no source path and so cannot say which of two
-- components' modules called @Main@ it belongs to. The @.hie@ file can, so it
-- picks the directory and the interface is read from the one it picked.
lookUpInterface :: HieDirectories -> ModuleKey -> RelPath -> IO (Answer [DeclaredInstance])
lookUpInterface (HieDirectories ds) mk rp = go [] ds
  where
    go :: [Text] -> [FilePath] -> IO (Answer [DeclaredInstance])
    go whys [] = pure (if null whys then NothingThere else Unusable (reverse whys))
    go whys (d : rest) = do
      here <- lookUp (HieDirectories [d]) mk rp
      case here of
        NothingThere -> go whys rest
        Unusable theirs -> go (reverse theirs ++ whys) rest
        Answered _ -> do
          let path = d </> artifactFileOf "hi" mk
          exists <- doesFileExist path
          if not exists
            then go whys rest
            else do
              result <- readDeclaredInstances path
              case result of
                Left err ->
                  go
                    (T.pack (unwords [path, "is there and this build of hopinion cannot read it:", T.unpack err]) : whys)
                    rest
                Right declared -> pure (Answered declared)
