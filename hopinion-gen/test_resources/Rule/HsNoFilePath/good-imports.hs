module Good where

import Path (Abs, File, Path, fromAbsFile)
import Path.IO (doesFileExist)
-- A module whose name only starts like the name of one that works on paths as
-- strings is not that module.
import System.DirectoryLike (thing)
import System.FilePathLike (other)

exists :: Path Abs File -> IO Bool
exists = doesFileExist

named :: Path Abs File -> String
named = fromAbsFile
