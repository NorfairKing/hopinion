module Bad where

import Control.Monad (unless, when)
import Control.Monad.Extra (ifM, whenM)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.ByteString as SB
import Path
import Path.IO

-- Bound, then branched on with an if.
readKey :: Path Abs File -> IO (Either String SB.ByteString)
readKey af = do
  fileExists <- doesFileExist af
  if fileExists
    then Right <$> SB.readFile (fromAbsFile af)
    else pure (Left "missing")

-- Lifted, and branched on with when.
removeIfThere :: (MonadIO m) => Path Abs File -> m ()
removeIfThere af = do
  exists <- liftIO $ doesFileExist af
  when exists $ removeFile af

-- Negated, and branched on with unless.
listUnlessGone :: Path Abs Dir -> IO ()
listUnlessGone ad = do
  exists <- doesDirExist ad
  unless (not exists) $ do
    _ <- listDir ad
    pure ()

-- Branched on with a case, in a later statement than the next one.
sizeOf :: Path Abs File -> IO (Maybe Int)
sizeOf af = do
  exists <- doesFileExist af
  putStrLn "checking"
  case exists of
    True -> Just . SB.length <$> SB.readFile (fromAbsFile af)
    False -> pure Nothing

-- Branched on inside the value it binds.
contentsOr :: Path Abs File -> IO SB.ByteString
contentsOr af = do
  exists <- doesFileExist af
  contents <- if exists then SB.readFile (fromAbsFile af) else pure SB.empty
  pure contents

-- Handed straight to a monadic conditional.
removeDirIfThere :: Path Abs Dir -> IO ()
removeDirIfThere ad = whenM (doesDirExist ad) (removeDirRecur ad)

readOrEmpty :: Path Abs File -> IO SB.ByteString
readOrEmpty af = ifM (doesFileExist af) (SB.readFile (fromAbsFile af)) (pure SB.empty)

-- Branched on with when, with the action in parentheses rather than behind $.
removeIfThereParenthesised :: Path Abs File -> IO ()
removeIfThereParenthesised af = do
  exists <- doesFileExist af
  when exists (removeFile af)

-- Branched on inside what is returned, without a $.
contentsOrNothing :: Path Abs File -> IO (Maybe (IO SB.ByteString))
contentsOrNothing af = do
  exists <- doesFileExist af
  pure (if exists then Just (SB.readFile (fromAbsFile af)) else Nothing)
