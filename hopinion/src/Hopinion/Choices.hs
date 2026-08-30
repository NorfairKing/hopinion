{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a repository has decided about the rules it is held to.
--
-- One file at the repository root, read by one parser. The development loop is
-- handed the repository and finds it; the derivations are handed a package each
-- and are told where it is, so both halves of a run answer to the same file
-- rather than to a list written twice. That is the whole reason this is a file
-- and not a flag: a rule turned off in a flake and not in the working tree is a
-- check whose cheapest feedback loop disagrees with its slowest.
--
-- Deliberately small. It says which rules this repository has decided against
-- and nothing else: which packages exist and which package set builds them are
-- things the Nix layer knows, and a second copy of them here would be a second
-- copy to disagree.
--
-- Read here rather than through @opt-env-conf@'s own configuration support,
-- which is why 'Hopinion.OptParse' still says @withoutConfig@. Where the file
-- is depends on which command is running: @check@ is handed the repository and
-- looks beside it, and a positional argument of a subcommand is not something
-- that can be resolved before the parser has run.
module Hopinion.Choices
  ( Choices (..),
    noChoices,
    choicesFile,
    readChoicesFrom,
    readChoicesIn,
  )
where

import Autodocodec
import Autodocodec.Yaml (eitherDecodeYamlViaCodec)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Rule.Id (RuleId)
import Path (Abs, Dir, Path, toFilePath)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

-- | Everything the file says, which is one thing so far.
newtype Choices = Choices
  { choicesDisabled :: [RuleId]
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Choices)

instance Validity Choices

-- | Optional with an empty default, so a file that exists and says nothing is
-- the same as no file. A repository that writes this to say something else
-- later should not have to restate that it wants every rule.
instance HasCodec Choices where
  codec =
    object "Choices" $
      Choices
        <$> optionalFieldWithOmittedDefault
          "disabled-rules"
          []
          "the rules this repository has decided against, which no run of it makes"
          .= choicesDisabled

-- | What a repository that has not written the file has decided, which is
-- nothing. A missing file is a real answer rather than an error: most
-- repositories want every rule, and having to write a file to say so would be a
-- file that says nothing.
noChoices :: Choices
noChoices = Choices {choicesDisabled = []}

choicesFile :: FilePath
choicesFile = "hopinion.yaml"

-- | The file at this path, or nothing decided when there is no file there.
--
-- A file that is there and does not parse is an error rather than a file
-- quietly ignored, and a name in it that is not a rule id is an error from the
-- codec, because a typo in here reads as a rule turned off and behaves as a
-- rule still running. That is the same silence the suppression mechanism exists
-- to prevent, one file over.
readChoicesFrom :: FilePath -> IO (Either Text Choices)
readChoicesFrom path = do
  there <- doesFileExist path
  if not there
    then pure (Right noChoices)
    else do
      contents <- BS.readFile path
      pure $ case eitherDecodeYamlViaCodec contents of
        Left err -> Left (T.pack (unwords [path ++ ":", show err]))
        Right choices -> Right choices

-- | The file beside a repository, which is what the development loop reads.
readChoicesIn :: Path Abs Dir -> IO (Either Text Choices)
readChoicesIn root = readChoicesFrom (toFilePath root </> choicesFile)
