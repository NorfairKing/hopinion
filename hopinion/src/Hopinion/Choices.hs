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
    parseChoices,
    readChoicesFrom,
    readChoicesIn,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as JSON
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import qualified Data.Yaml as Yaml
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

-- | The keys this file may hold, named once so the codec below and the check
-- that refuses an unknown key cannot come to disagree about what is allowed.
disabledRulesKey :: Text
disabledRulesKey = "disabled-rules"

knownKeys :: [Text]
knownKeys = [disabledRulesKey]

-- | Optional with an empty default, so a file that exists and says nothing is
-- the same as no file. A repository that writes this to say something else
-- later should not have to restate that it wants every rule.
instance HasCodec Choices where
  codec =
    object "Choices" $
      Choices
        <$> optionalFieldWithOmittedDefault
          disabledRulesKey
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

-- | What a file says, or what is wrong with it.
--
-- Every way of getting this file wrong is an error rather than a file quietly
-- ignored, because every one of them reads as a rule turned off and behaves as
-- a rule still running. That is the same silence the suppression mechanism
-- exists to prevent, one file over, and it is worth spelling out because the
-- mistakes are not all in the same place:
--
-- A name that is not a rule id, or is a rule nothing answers to, is refused by
-- the codec and by the rule set respectively.
--
-- A key nobody has heard of is refused here. @disabled_rules@ for
-- @disabled-rules@ is a rule the writer believes is off and that every run
-- still makes, and a codec that ignores what it does not recognise would let
-- that stand.
--
-- A file holding nothing at all is not one of them. It is a repository that has
-- written the file and decided nothing yet, which is what it says.
parseChoices :: FilePath -> BS.ByteString -> Either Text Choices
parseChoices path contents = do
  value <-
    first
      (\err -> said (unwords ["is not YAML:", Yaml.prettyPrintParseException err]))
      (Yaml.decodeEither' contents)
  case value of
    JSON.Null -> Right noChoices
    JSON.Object o -> do
      assertOnlyKnownKeys (map Key.toText (KeyMap.keys o))
      first (said . unwords . words) (JSON.parseEither parseJSONViaCodec value)
    _ -> Left (said "holds something that is not a set of settings.")
  where
    said what = T.pack (unwords [path, what])

    assertOnlyKnownKeys keys = case filter (`notElem` knownKeys) keys of
      [] -> Right ()
      unknown ->
        Left
          ( said
              ( unwords
                  [ "sets",
                    T.unpack (T.intercalate ", " unknown) ++ ",",
                    "which mean nothing here. A setting this file does not know is a decision",
                    "nothing acts on, so it is refused rather than ignored. It knows:",
                    T.unpack (T.intercalate ", " knownKeys)
                  ]
              )
          )

-- | The file at this path, which has to be there.
--
-- Named rather than found, so a name that is not a file is a mistake in what
-- named it rather than a repository that decided nothing. Only the check
-- builders name this file, and they name a path in the store.
readChoicesFrom :: FilePath -> IO (Either Text Choices)
readChoicesFrom path = do
  there <- doesFileExist path
  if not there
    then pure (Left (T.pack (unwords ["There is no file at", path ++ ", and it was named as this repository's", choicesFile])))
    else parseChoices path <$> BS.readFile path

-- | The file beside a repository, which is what the development loop reads.
--
-- Absence is a real answer here, where it is an error above: most repositories
-- want every rule, and having to write a file to say so would be a file that
-- says nothing.
readChoicesIn :: Path Abs Dir -> IO (Either Text Choices)
readChoicesIn root = do
  let path = toFilePath root </> choicesFile
  there <- doesFileExist path
  if not there
    then pure (Right noChoices)
    else parseChoices path <$> BS.readFile path
