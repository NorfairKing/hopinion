module Bad where

import System.Directory (doesFileExist)
import qualified System.Directory.Internal as Internal
import System.FilePath ((</>))
import qualified System.FilePath.Posix as Posix

-- Every import that works on paths as strings, including the modules below
-- them.
exists :: IO Bool
exists = doesFileExist ("a" </> "b")
