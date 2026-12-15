module Good where

import qualified Data.ByteString as SB
import Path
import Path.IO

-- Absence handled where it happens.
readKey :: Path Abs File -> IO (Either String SB.ByteString)
readKey af = do
  mContents <- forgivingAbsence (SB.readFile (fromAbsFile af))
  pure $ case mContents of
    Nothing -> Left "missing"
    Just contents -> Right contents

removeIfThere :: Path Abs File -> IO ()
removeIfThere af = ignoringAbsence (removeFile af)

-- Reporting whether a path exists decides nothing about it.
report :: Path Abs File -> IO ()
report af = do
  exists <- doesFileExist af
  print exists

-- A branch on something other than the answer.
unrelated :: Bool -> Path Abs File -> IO Bool
unrelated verbose af = do
  exists <- doesFileExist af
  if verbose then putStrLn "checked" else pure ()
  pure exists
