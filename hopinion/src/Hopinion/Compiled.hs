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
    compiledModuleOf,
    couldGenerateMentionOf,
    sameSourceFile,
  )
where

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

-- | Where a build collected its @.hie@ output, if a build was involved at all.
--
-- Empty is the ordinary case: hopinion reads source and needs no build, so
-- every question a rule would have asked here goes unanswered and the rule
-- decides what to do about that.
newtype HieDirectories = HieDirectories [FilePath]
  deriving (Show, Eq)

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
-- Opaque, because the two ways of having nothing to say about a module are one
-- answer and nothing should be able to tell them apart: the module belongs to
-- another scope, or nothing could be read for it.
newtype CompiledModules = CompiledModules (Map ModuleKey (Deferred (Maybe CompiledModule)))

-- | A project scope is every package's, so these combine. Combining shares what
-- is deferred rather than deferring again, which is what keeps one module one
-- read however many scopes hold it.
instance Semigroup CompiledModules where
  CompiledModules a <> CompiledModules b = CompiledModules (M.union a b)

instance Monoid CompiledModules where
  mempty = CompiledModules M.empty

-- | Every one of these modules, ready to be asked about and not yet looked for.
--
-- A module is named by its key and by the file it came from, because the key
-- alone does not identify it: a package with four test suites has four modules
-- called @Main@, in four files, and only one of them is the one being asked
-- about.
compiledModulesFor :: HieDirectories -> [(ModuleKey, RelPath)] -> IO CompiledModules
compiledModulesFor dirs mks =
  CompiledModules . M.fromList <$> traverse (\(mk, rp) -> (,) mk <$> defer (lookUp dirs mk rp)) mks

-- | Asking, which is what reads the file, the first time anything asks.
compiledModuleOf :: ModuleKey -> CompiledModules -> IO (Maybe CompiledModule)
compiledModuleOf mk (CompiledModules m) = maybe (pure Nothing) demand (M.lookup mk m)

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
couldGenerateMentionOf :: Text -> ModuleKey -> CompiledModules -> IO Bool
couldGenerateMentionOf name mk compiled = do
  found <- compiledModuleOf mk compiled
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
-- since the directory it built in has no relation to the repository. That reads
-- as "nothing known about this module", which is the safe direction and the
-- same answer as having no @.hie@ file at all. Under the builders this tool
-- ships, cabal always compiles a package's own modules by a path relative to
-- that package, so there are always at least two.
sameSourceFile :: FilePath -> RelPath -> Bool
sameSourceFile compiled rp =
  case (backwards compiled, backwards (T.unpack (relPathText rp))) of
    (theirs@(_ : _ : _), ours@(_ : _ : _)) -> and (zipWith (==) theirs ours)
    _ -> False
  where
    backwards = reverse . filter (/= ".") . splitDirectories

-- | Where a module's file is, by the layout @-hiedir@ writes: @A.B.C@ is
-- @A\/B\/C.hie@ under one of the directories.
--
-- Every way of not finding an answer is the same answer. A directory that does
-- not hold this module belongs to another package, a file another compiler
-- wrote cannot be read, and a file that turns out to be a different module is a
-- layout that lied.
--
-- The file it came from is checked as well as the module it declares, so that a
-- @Main.hie@ belonging to one test suite is not read as another's. GHC records
-- the path it was given, which is relative to the package, against a path here
-- that is relative to the repository, so one ends the other. That is also what
-- makes a stale tree read as nothing rather than as the wrong module.
lookUp :: HieDirectories -> ModuleKey -> RelPath -> IO (Maybe CompiledModule)
lookUp (HieDirectories dirs) mk rp = go dirs
  where
    relative :: FilePath
    relative = joinPath (map T.unpack (T.splitOn "." (moduleKeyText mk))) <.> "hie"

    isTheModule :: CompiledModule -> Bool
    isTheModule compiled =
      compiledModuleName compiled == moduleKeyText mk
        && sameSourceFile (compiledModuleFile compiled) rp

    go :: [FilePath] -> IO (Maybe CompiledModule)
    go [] = pure Nothing
    go (d : rest) = do
      let path = d </> relative
      exists <- doesFileExist path
      if not exists
        then go rest
        else do
          result <- readCompiledModule path
          case result of
            Left _ -> go rest
            Right compiled -> if isTheModule compiled then pure (Just compiled) else go rest
