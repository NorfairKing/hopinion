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
    compiledModulesFor,
    uncoveredModules,
    compiledModuleOf,
    couldGenerateMentionOf,
    sameSourceFile,
  )
where

import Control.Exception (throwIO)
import Control.Monad (filterM)
import Data.List (nub)
import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Deferred
import Hopinion.Facts
import Hopinion.Hie (readCompiledModule)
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
    compiledModulesByFile :: !(Map RelPath (ModuleKey, Deferred (Maybe CompiledModule)))
  }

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
  entries <- traverse (\(mk, rp) -> (,) rp . (,) mk <$> defer (lookUp dirs mk rp)) mks
  pure
    CompiledModules
      { compiledModulesDirs = dirs,
        compiledModulesByFile = M.fromList entries
      }

-- | Every module the build promised to account for and did not.
--
-- Nothing is promised when no directory was given, which is the run that has no
-- build behind it. Given one, this is the assertion that it is complete, and it
-- exists because an artifact tree that misses a module is indistinguishable at
-- the point of use from a run with no artifacts at all: both say nothing, and a
-- rule that is told nothing abstains. Every silent hole this tool has had cost
-- a false answer before anyone noticed it, so a build that covers less than it
-- was read from is a failure rather than a quieter check.
--
-- Three ways it has actually happened: a package set that does not compile test
-- code, so the components where an obligation is met are missing wholesale; a
-- collection rooted where the compiler wrote rather than where a module's own
-- path starts; and two components whose modules are both called @Main@ merged
-- into one tree, where one file has to stand for both.
--
-- Asked of the file system rather than of the files, so this stays a stat per
-- module and the reading stays deferred to the rules that want it.
uncoveredModules :: CompiledModules -> IO [RelPath]
uncoveredModules cm = case compiledModulesDirs cm of
  HieDirectories [] -> pure []
  dirs ->
    map fst
      <$> filterM
        (\(_, (mk, _)) -> not <$> anyDirectoryHolds dirs mk)
        (M.toList (compiledModulesByFile cm))

anyDirectoryHolds :: HieDirectories -> ModuleKey -> IO Bool
anyDirectoryHolds (HieDirectories dirs) mk =
  or <$> traverse (\d -> doesFileExist (d </> hieFileOf mk)) dirs

-- | Where a module's file is, by the layout @-hiedir@ writes: @A.B.C@ is
-- @A\/B\/C.hie@ under one of the directories.
hieFileOf :: ModuleKey -> FilePath
hieFileOf mk = joinPath (map T.unpack (T.splitOn "." (moduleKeyText mk))) <.> "hie"

-- | Asking, which is what reads the file, the first time anything asks.
--
-- A module of another scope is not here at all, and that is an answer: nothing
-- is known about it and nothing was promised. A module that is here and whose
-- file cannot be found is the other thing entirely, since a build said it would
-- be, so that fails loudly rather than passing for ignorance.
compiledModuleOf :: RelPath -> CompiledModules -> IO (Maybe CompiledModule)
compiledModuleOf rp cm = case M.lookup rp (compiledModulesByFile cm) of
  Nothing -> pure Nothing
  Just (mk, deferred) -> do
    found <- demand deferred
    case (found, compiledModulesDirs cm) of
      (Just compiled, _) -> pure (Just compiled)
      (Nothing, HieDirectories []) -> pure Nothing
      (Nothing, HieDirectories dirs) -> promisedButAbsent mk rp dirs

promisedButAbsent :: ModuleKey -> RelPath -> [FilePath] -> IO a
promisedButAbsent mk rp dirs =
  throwIO
    ( userError
        ( unwords
            ( [ "A build's .hie files were given, so every module has to be covered by them, but",
                T.unpack (moduleKeyText mk),
                "from",
                T.unpack (relPathText rp),
                "is in none of them:"
              ]
                ++ dirs
                ++ [ "A rule asked what that module's code generates and would have been told nothing,",
                     "which reads exactly like a module that generates nothing."
                   ]
            )
        )
    )

-- | Whether code this module generates could mention a name.
--
-- What every rule that abstains for generated code actually wants to know, and
-- there are six obligation rules coming that will all want it about a different
-- class. The shape is forced by what a @.hie@ file keeps: a splice's expansion
-- arrives flattened into a set of names, so the set over-approximates what was
-- generated and a name may be in it because a constraint or a helper mentions
-- it. Its absence is therefore conclusive and its presence is not, which is
-- exactly the asymmetry an abstention needs: an abstention is a claim of
-- ignorance, and ignorance is discharged by a negative.
--
-- Nothing known is not the same as nothing there, so a module no build spoke
-- for could mention anything.
couldGenerateMentionOf :: Text -> RelPath -> CompiledModules -> IO Bool
couldGenerateMentionOf name rp compiled = do
  found <- compiledModuleOf rp compiled
  pure $ case found of
    Nothing -> True
    Just c -> S.member name (compiledModuleNames c)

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
lookUp :: HieDirectories -> ModuleKey -> RelPath -> IO (Maybe CompiledModule)
lookUp (HieDirectories dirs) mk rp = go dirs
  where
    isTheModule :: CompiledModule -> Bool
    isTheModule compiled =
      compiledModuleName compiled == moduleKeyText mk
        && sameSourceFile (compiledModuleFile compiled) rp

    go :: [FilePath] -> IO (Maybe CompiledModule)
    go [] = pure Nothing
    go (d : rest) = do
      let path = d </> hieFileOf mk
      exists <- doesFileExist path
      if not exists
        then go rest
        else do
          result <- readCompiledModule path
          case result of
            Left _ -> go rest
            Right compiled -> if isTheModule compiled then pure (Just compiled) else go rest
