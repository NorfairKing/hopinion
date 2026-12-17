{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | What a rule about the repository's files is told is there.
--
-- Each case builds the repository it is about in a temporary directory,
-- because the cases are links, pipes and bytes, which a checked-in resource
-- either cannot hold or would hold differently in a Nix build.
module Hopinion.RepositorySpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hopinion.Report (Failure (..), failureComplaints)
import Hopinion.Repository
import Hopinion.Rule (renderRuleSetError, ruleSet)
import Hopinion.Rule.Gen (exampleRepositoryRule)
import Hopinion.Run (runRepositoryCommand)
import Path (reldir, relfile, toFilePath, (</>))
import Path.IO (createFileLink, ensureDir, withSystemTempDir)
import System.Posix.Files (createNamedPipe, createSymbolicLink, nullFileMode, ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import Test.Syd
import Text.Colour (TerminalCapabilities (..), renderChunksText)

spec :: Spec
spec = describe "readRepositoryFile" $ do
  it "reads a file below the root" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      ensureDir (tmp </> [reldir|nix|])
      BS.writeFile (toFilePath (tmp </> [relfile|nix/hlint.yaml|])) (TE.encodeUtf8 "- ignore: {}\n")
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|nix/hlint.yaml|] `shouldReturn` Just "- ignore: {}\n"

  it "says a file that is not there is not there" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Nothing

  it "reads an empty file as there and empty" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      BS.writeFile (toFilePath (tmp </> [relfile|.hlint.yaml|])) mempty
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Just ""

  -- A link a repository checks in reads the same in a store copy of it, so it
  -- is followed.
  it "follows a relative link to a file inside the repository" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      ensureDir (tmp </> [reldir|nix|])
      BS.writeFile (toFilePath (tmp </> [relfile|nix/hlint.yaml|])) (TE.encodeUtf8 "- ignore: {}\n")
      createFileLink [relfile|nix/hlint.yaml|] (tmp </> [relfile|.hlint.yaml|])
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Just "- ignore: {}\n"

  it "says a dangling link is not there" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      createFileLink [relfile|nix/hlint.yaml|] (tmp </> [relfile|.hlint.yaml|])
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Nothing

  -- A store copy of the repository would not have what such a link points at.
  it "says a link to a file outside the repository is not there" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      ensureDir (tmp </> [reldir|repo|])
      BS.writeFile (toFilePath (tmp </> [relfile|outside.yaml|])) (TE.encodeUtf8 "- ignore: {}\n")
      createFileLink (tmp </> [relfile|outside.yaml|]) (tmp </> [relfile|repo/.hlint.yaml|])
      repo <- openRepository (tmp </> [reldir|repo|])
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Nothing

  -- Not empty: a pipe has no contents to be empty, and reading one would wait
  -- for a writer.
  it "says a named pipe is not there" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      createNamedPipe (toFilePath (tmp </> [relfile|.hlint.yaml|])) (unionFileModes ownerReadMode ownerWriteMode)
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Nothing

  it "says a directory is not there as a file" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      ensureDir (tmp </> [reldir|.hlint.yaml|])
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Nothing

  -- A byte that is not UTF-8 is not a file that is not there, so it is read the
  -- way a module's source is: as the replacement character.
  it "reads bytes that are not UTF-8 as the replacement character" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      BS.writeFile (toFilePath (tmp </> [relfile|README|])) (BS.pack [0x61, 0xff, 0x62])
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|README|] `shouldReturn` Just "a\xfffd\&b"

  it "says a link loop is not there" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      createFileLink [relfile|b.yaml|] (tmp </> [relfile|a.yaml|])
      createFileLink [relfile|a.yaml|] (tmp </> [relfile|b.yaml|])
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|a.yaml|] `shouldReturn` Nothing

  it "says a path through a file is not there" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      BS.writeFile (toFilePath (tmp </> [relfile|inside.yaml|])) (TE.encodeUtf8 "- ignore: {}\n")
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|inside.yaml/x|] `shouldReturn` Nothing

  -- A store copy of the repository is somewhere else, so an absolute link
  -- names the original even when that is inside the repository.
  it "says an absolute link is not there, even to a file inside the repository" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      BS.writeFile (toFilePath (tmp </> [relfile|real.yaml|])) (TE.encodeUtf8 "- ignore: {}\n")
      createFileLink (tmp </> [relfile|real.yaml|]) (tmp </> [relfile|.hlint.yaml|])
      repo <- openRepository tmp
      readRepositoryFile repo [relfile|.hlint.yaml|] `shouldReturn` Nothing

  -- A store copy has nothing outside the repository to pass through on the way
  -- back in.
  it "says a path that leaves the repository through a link is not there, even when it comes back" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      ensureDir (tmp </> [reldir|repo|])
      ensureDir (tmp </> [reldir|out|])
      BS.writeFile (toFilePath (tmp </> [relfile|repo/real.yaml|])) (TE.encodeUtf8 "- ignore: {}\n")
      -- Written as text, because a path cannot hold a parent directory.
      createSymbolicLink "../out" (toFilePath (tmp </> [relfile|repo/sub|]))
      createSymbolicLink "../repo" (toFilePath (tmp </> [relfile|out/back|]))
      repo <- openRepository (tmp </> [reldir|repo|])
      readRepositoryFile repo [relfile|sub/back/real.yaml|] `shouldReturn` Nothing

  -- It is there, so calling it absent would be a wrong answer, and the rule
  -- cannot tell what it says, so the run says it could not tell.
  it "reports a file that is there and cannot be read as a failure naming it" $
    withSystemTempDir "hopinion-repository" $ \tmp -> do
      BS.writeFile (toFilePath (tmp </> [relfile|README|])) (TE.encodeUtf8 "THIS README IS SHOUTING.\n")
      setFileMode (toFilePath (tmp </> [relfile|README|])) nullFileMode
      rs <-
        either
          (expectationFailure . T.unpack . renderChunksText WithoutColours . renderRuleSetError)
          pure
          (ruleSet [exampleRepositoryRule] [])
      runRepositoryCommand rs tmp
        `shouldReturn` failureComplaints [FailureRepositoryFileUnreadable [relfile|README|]]
