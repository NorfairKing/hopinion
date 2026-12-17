module Bad where

import Path
import Path.IO

-- Run behind a maybe that answers False where the path does not parse.
listIfDirectory :: FilePath -> IO [Path Abs File]
listIfDirectory fp = do
  isDirectory <- maybe (pure False) doesDirExist (parseAbsDir fp)
  case (isDirectory, parseAbsDir fp) of
    (True, Just ad) -> snd <$> listDir ad
    _ -> pure []
