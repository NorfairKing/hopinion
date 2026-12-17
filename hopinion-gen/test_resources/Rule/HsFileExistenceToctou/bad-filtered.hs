module Bad where

import Control.Monad (filterM)
import qualified Data.ByteString as SB
import Path
import Path.IO

-- Filtered on, and acted on after.
readAll :: [Path Abs File] -> IO [SB.ByteString]
readAll afs = do
  there <- filterM doesFileExist afs
  mapM (SB.readFile . fromAbsFile) there

-- Kept by a guard, and acted on by whoever asked.
existing :: Path Abs File -> IO [Path Abs File]
existing af = do
  exists <- doesFileExist af
  pure [af | exists]

-- Answered and handed back, for a caller to branch on.
isThere :: Path Abs Dir -> IO Bool
isThere = doesDirExist
