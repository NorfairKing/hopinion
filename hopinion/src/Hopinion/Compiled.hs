{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Finding what a compiler wrote down about the modules under check.
--
-- The reading itself is in @hopinion-hie@, which is version-locked to a
-- compiler and therefore kept at arm's length. This is the part that decides
-- which file belongs to which module, and what a missing one means, which is
-- the same thing as never having been given one.
module Hopinion.Compiled
  ( HieDirectories (..),
    noHieDirectories,
    CompiledModules,
    compiledModulesFor,
  )
where

import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (catMaybes)
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Hie (readCompiledModule)
import System.Directory (doesFileExist)
import System.FilePath (joinPath, (<.>), (</>))

-- | Where a build collected its @.hie@ output, if a build was involved at all.
--
-- Empty is the ordinary case: hopinion reads source and needs no build, so
-- every question a rule would have asked here goes unanswered and the rule
-- decides what to do about that.
newtype HieDirectories = HieDirectories [FilePath]
  deriving (Show, Eq)

noHieDirectories :: HieDirectories
noHieDirectories = HieDirectories []

-- | The modules of one scope that a build had something to say about.
--
-- A module missing from the map is one nothing was read for, which is what a
-- run given no directories looks like for every module at once. It is not the
-- same as a module the compiler saw nothing in, and a rule that treats the two
-- alike is a rule that concludes something from a build that never happened.
type CompiledModules = Map ModuleKey CompiledModule

-- | Look every one of these modules up, by the layout @-hiedir@ writes: @A.B.C@
-- is @A\/B\/C.hie@ under one of the directories.
--
-- Every way of not finding an answer leaves the module out of the map. A
-- directory that does not hold it belongs to another package, a file another
-- compiler wrote cannot be read, and a file that turns out to be a different
-- module is a layout that lied.
compiledModulesFor :: HieDirectories -> [ModuleKey] -> IO CompiledModules
compiledModulesFor dirs mks = M.fromList . catMaybes <$> traverse look mks
  where
    look mk = fmap (mk,) <$> compiledModuleFor dirs mk

compiledModuleFor :: HieDirectories -> ModuleKey -> IO (Maybe CompiledModule)
compiledModuleFor (HieDirectories dirs) mk = go dirs
  where
    relative :: FilePath
    relative = joinPath (map T.unpack (T.splitOn "." (moduleKeyText mk))) <.> "hie"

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
