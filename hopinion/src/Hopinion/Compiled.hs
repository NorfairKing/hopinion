{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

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
    compiledModulesOf,
    compiledModuleOf,
    compiledModulesFor,
    compiledModuleFor,
  )
where

import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Hie (readCompiledModule)
import System.Directory (doesFileExist)
import System.FilePath (joinPath, (<.>), (</>))
import System.IO.Unsafe (unsafeInterleaveIO)

-- | Where a build collected its @.hie@ output, if a build was involved at all.
--
-- Empty is the ordinary case: hopinion reads source and needs no build, so
-- every question a rule would have asked here goes unanswered and the rule
-- decides what to do about that.
newtype HieDirectories = HieDirectories [FilePath]
  deriving (Show, Eq)

noHieDirectories :: HieDirectories
noHieDirectories = HieDirectories []

-- | What a build said about the modules of one scope.
--
-- Opaque, because the two ways of having nothing to say about a module are one
-- answer and nothing should be able to tell them apart: the module belongs to
-- another scope, or nothing could be read for it.
newtype CompiledModules = CompiledModules (Map ModuleKey (Maybe CompiledModule))

-- | A project scope is every package's, so these combine.
instance Semigroup CompiledModules where
  CompiledModules a <> CompiledModules b = CompiledModules (M.union a b)

instance Monoid CompiledModules where
  mempty = CompiledModules M.empty

compiledModulesOf :: [(ModuleKey, Maybe CompiledModule)] -> CompiledModules
compiledModulesOf = CompiledModules . M.fromList

compiledModuleOf :: ModuleKey -> CompiledModules -> Maybe CompiledModule
compiledModuleOf mk (CompiledModules m) = M.findWithDefault Nothing mk m

-- | Every one of these modules, ready to be looked at and not yet looked at.
compiledModulesFor :: HieDirectories -> [ModuleKey] -> IO CompiledModules
compiledModulesFor dirs mks =
  compiledModulesOf <$> traverse (\mk -> (mk,) <$> compiledModuleFor dirs mk) mks

-- | What the compiler said about one module, read when something asks and not
-- before, by the layout @-hiedir@ writes: @A.B.C@ is @A\/B\/C.hie@ under one of
-- the directories.
--
-- Deferred rather than done, and this is the one place in the tool that defers
-- an effect, so it is worth being exact about why and about what it rests on.
--
-- Most modules generate no code, most rules ask nothing about the ones that do,
-- and a @.hie@ file is large enough that reading one is a few milliseconds. A
-- run that read every module's would spend more time on files nothing looks at
-- than on all of its own work. Which of them are worth reading is not knowable
-- in advance either, since it is the rules that decide, and a rule made to
-- declare its appetite in advance is a rule that can be wrong about it in
-- silence.
--
-- Three things make deferring it safe here. The file is read-only and outlives
-- the run, so nothing changes under it and there is no handle to order against
-- anything. Forcing this cannot throw, because 'readCompiledModule' catches and
-- forces inside itself. And nothing outlives the run that could force it later:
-- what a rule makes of this is findings and abstentions, which are plain data.
--
-- Reading at most once comes with it, and comes with it at every scope, because
-- this is one value: the module rule that looks at it, the package scope that
-- holds it and the project scope that holds that all share one read. The split
-- path reads again in the project process, which never saw the module and so
-- has no value to share.
compiledModuleFor :: HieDirectories -> ModuleKey -> IO (Maybe CompiledModule)
compiledModuleFor (HieDirectories dirs) mk = unsafeInterleaveIO (go dirs)
  where
    relative :: FilePath
    relative = joinPath (map T.unpack (T.splitOn "." (moduleKeyText mk))) <.> "hie"

    -- Every way of not finding an answer is the same answer. A directory that
    -- does not hold this module belongs to another package, a file another
    -- compiler wrote cannot be read, and a file that turns out to be a
    -- different module is a layout that lied.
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
            Right compiled ->
              if compiledModuleName compiled == moduleKeyText mk
                then pure (Just compiled)
                else go rest
