{-# LANGUAGE OverloadedStrings #-}

-- | Finding what a compiler wrote down about a module.
--
-- The reading itself is in @hopinion-hie@, which is version-locked to a
-- compiler and therefore kept at arm's length. This is the part that decides
-- which file to read and what a missing one means, and it means the same thing
-- as never having been given one.
module Hopinion.Compiled
  ( HieDirectories (..),
    noHieDirectories,
    compiledNamesFor,
  )
where

import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Hie (CompiledModule (..), readCompiledModule)
import System.Directory (doesFileExist)
import System.FilePath (joinPath, (<.>), (</>))

-- | Where a build collected its @.hie@ output, if a build was involved at all.
--
-- Empty is the ordinary case: hopinion reads source and needs no build, so
-- everything that would have been answered from here stays unanswered and the
-- rules that asked abstain.
newtype HieDirectories = HieDirectories [FilePath]
  deriving (Show, Eq)

noHieDirectories :: HieDirectories
noHieDirectories = HieDirectories []

-- | What the compiler saw in one module, by the layout @-hiedir@ writes:
-- @A.B.C@ is @A\/B\/C.hie@ under one of the directories.
--
-- Every way of not getting an answer is the same answer. A directory that does
-- not hold this module belongs to another package, a file another compiler
-- wrote cannot be read, and a file that turns out to be a different module is a
-- layout that lied. In all three the caller abstains, which is what it does
-- when there are no directories at all.
compiledNamesFor :: HieDirectories -> ModuleKey -> IO CompiledNames
compiledNamesFor (HieDirectories dirs) mk = go dirs
  where
    relative :: FilePath
    relative = joinPath (map T.unpack (T.splitOn "." (moduleKeyText mk))) <.> "hie"

    go :: [FilePath] -> IO CompiledNames
    go [] = pure CompiledNamesUnread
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
                then pure (CompiledNames (compiledModuleNames compiled))
                else go rest
