{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A repository's files, read by the path a rule names, for the rules about
-- the repository rather than about its code: what its tools are configured
-- with, and where things are.
--
-- A file is there or it is not, and the answer has to be the same in a local
-- run and under Nix, where the repository is a copy of its source in the
-- store, somewhere else.
-- So a path is walked one step at a time from the root, following a link only
-- while its target is relative and every step stays inside the repository: an
-- absolute target names the original rather than the copy, and a step outside
-- passes through something the copy does not have, even when a later step
-- comes back in.
-- A path that leaves, dangles, loops or passes through a file is not there,
-- and neither is anything that is not a regular file at the end of it, such
-- as a directory or a named pipe.
--
-- What a flake hands over is what git tracks, so a file git does not track is
-- not in a flake's source even when it is there locally.
module Hopinion.Repository
  ( Repository,
    openRepository,
    readRepositoryFile,
    RepositoryFileUnreadable (..),
  )
where

import Control.Exception (Exception, handleJust, onException, throwIO, tryJust)
import Control.Monad (guard)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Foreign.C.Error (Errno (..), eLOOP)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import Path (Abs, Dir, File, Path, Rel, toFilePath)
import Path.IO (canonicalizePath)
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Files (getFdStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink, readSymbolicLink)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdToHandle, openFd)

-- | A repository, by its root with every link in the root's own path resolved.
newtype Repository = Repository
  { unRepository :: Path Abs Dir
  }

openRepository :: Path Abs Dir -> IO Repository
openRepository dir = Repository <$> canonicalizePath dir

-- | What the file at this path in the repository says, or 'Nothing' when no
-- regular file is there by the walk described above.
--
-- Undecodable bytes are read leniently, as a module's source is, because a
-- byte that is not UTF-8 is not the same thing as a file that is not there.
readRepositoryFile :: Repository -> Path Rel File -> IO (Maybe Text)
readRepositoryFile repo rp =
  handleJust (guard . isPermissionError) (\() -> throwIO (RepositoryFileUnreadable rp)) $ do
    resolved <- resolveInside repo (T.splitOn "/" (T.pack (toFilePath rp)))
    case resolved of
      Nothing -> pure Nothing
      Just steps -> fmap (TE.decodeUtf8With TE.lenientDecode) <$> readRegularFile (inRepository repo steps)

-- | A file, or a directory on the way to it, that is there and that this
-- process may not read.
--
-- Thrown rather than answered, because it is neither answer a rule can be
-- given: the file is there, so it is not absent, and what it says is not
-- known. The command running the rules turns it into a failure of the run.
newtype RepositoryFileUnreadable = RepositoryFileUnreadable
  { unRepositoryFileUnreadable :: Path Rel File
  }
  deriving stock (Show)

instance Exception RepositoryFileUnreadable

-- | The steps from the root to where a path leads, or 'Nothing' when it leads
-- out of the repository, nowhere, or round in a circle.
--
-- The steps taken so far are kept nearest first, so that a parent step pops
-- one.
-- A link's target replaces the link and is walked from the directory the link
-- is in.
-- The bound on links followed is the one the kernel puts on a single lookup,
-- which is what makes a loop an answer rather than a hang.
resolveInside :: Repository -> [Text] -> IO (Maybe [Text])
resolveInside repo =
  let go :: Int -> [Text] -> [Text] -> IO (Maybe [Text])
      go links taken = \case
        [] -> pure (Just (reverse taken))
        step : rest
          | step == "" || step == "." -> go links taken rest
          | step == ".." -> case taken of
              [] -> pure Nothing
              _ : up -> go links up rest
          | otherwise -> do
              let here = inRepository repo (reverse (step : taken))
              status <- absentAsNothing (getSymbolicLinkStatus here)
              case status of
                Nothing -> pure Nothing
                Just s
                  | isSymbolicLink s ->
                      if links <= 0
                        then pure Nothing
                        else do
                          target <- T.pack <$> readSymbolicLink here
                          if "/" `T.isPrefixOf` target
                            then pure Nothing
                            else go (links - 1) taken (T.splitOn "/" target ++ rest)
                  | isDirectory s || null rest -> go links (step : taken) rest
                  | otherwise -> pure Nothing
   in go (40 :: Int) []

-- | Where the steps lead on this machine, as the text the system calls take.
inRepository :: Repository -> [Text] -> String
inRepository repo steps = T.unpack (T.concat [T.pack (toFilePath (unRepository repo)), T.intercalate "/" steps])

-- | Opened and then asked what it is, rather than asked and then opened, so
-- that the answer is about the file that is read.
--
-- Opened without blocking, because opening a named pipe to read from it
-- otherwise waits for a writer that may never come.
readRegularFile :: String -> IO (Maybe BS.ByteString)
readRegularFile p = do
  opened <- absentAsNothing (openFd p ReadOnly defaultFileFlags {nonBlock = True})
  case opened of
    Nothing -> pure Nothing
    Just fd -> do
      status <- getFdStatus fd `onException` closeFd fd
      if isRegularFile status
        then do
          h <- fdToHandle fd `onException` closeFd fd
          Just <$> BS.hGetContents h
        else Nothing <$ closeFd fd

-- | The ways a path can turn out not to lead to a file: nothing there, a file
-- where a directory was needed, and too many links. The walk rules out the
-- last two before it opens anything, and this is what keeps a file changed in
-- between from becoming an exception rather than an answer.
absentAsNothing :: IO a -> IO (Maybe a)
absentAsNothing act =
  let isLoop :: IOException -> Bool
      isLoop e = case (ioe_errno e, eLOOP) of
        (Just n, Errno loop) -> n == loop
        (Nothing, _) -> False
   in either (const Nothing) Just
        <$> tryJust
          (\e -> guard (isDoesNotExistError e || ioe_type e == InappropriateType || isLoop e))
          act
