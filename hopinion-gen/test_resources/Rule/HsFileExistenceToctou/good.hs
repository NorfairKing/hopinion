module Good where

import Control.Exception (tryJust)
import qualified Data.ByteString as SB
import GHC.IO.Exception (IOErrorType (InappropriateType))
import Path
import Path.IO
import System.IO.Error (ioeGetErrorType)

-- Absence handled where it happens.
readKey :: Path Abs File -> IO (Either String SB.ByteString)
readKey af = do
  mContents <- forgivingAbsence (SB.readFile (fromAbsFile af))
  pure $ case mContents of
    Nothing -> Left "missing"
    Just contents -> Right contents

removeIfThere :: Path Abs File -> IO ()
removeIfThere af = ignoringAbsence (removeFile af)

-- The kind of path told apart by the action that needs a directory.
filesOrItself :: Path Abs Dir -> IO (Either () [Path Abs File])
filesOrItself ad =
  fmap snd
    <$> tryJust
      (\e -> if ioeGetErrorType e == InappropriateType then Just () else Nothing)
      (listDir ad)
