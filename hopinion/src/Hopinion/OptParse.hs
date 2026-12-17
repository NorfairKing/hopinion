{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hopinion.OptParse
  ( Settings (..),
    Dispatch (..),
    RawSourceRoot (..),
    getSettings,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Rule.Id (RuleId, parseRuleId)
import OptEnvConf
import Path (Dir, File, Path, Rel, SomeBase, parseRelDir, parseSomeDir, parseSomeFile)
import Paths_hopinion (version)

data Settings = Settings
  { settingsDispatch :: !Dispatch,
    -- | Where the repository says which rules it has decided against, when the
    -- command was given a package rather than a repository and so cannot look
    -- beside it.
    settingsHopinionFile :: !(Maybe (SomeBase File))
  }

-- | A source root as it was typed, before anything has looked at the disk.
--
-- 'SomeBase' rather than an absolute directory, because which of the two it is
-- is all a parser can know: making it absolute needs the working directory,
-- which is IO, and the command layer does that. What a parser can refuse is
-- text that is no directory at all, and it does.
--
-- The prefix is relative by construction: it is what a reported path is
-- prefixed with, and an absolute one would name a place outside the repository.
data RawSourceRoot = RawSourceRoot
  { rawSourceRootDir :: !(SomeBase Dir),
    rawSourceRootPrefix :: !(Maybe (Path Rel Dir))
  }

data Dispatch
  = DispatchPackage !RawSourceRoot !(SomeBase Dir) !(SomeBase Dir) !(NonEmpty (SomeBase Dir))
  | DispatchProject ![SomeBase Dir] ![Text] ![RawSourceRoot] !(SomeBase Dir)
  | DispatchRepository !(SomeBase Dir) !(SomeBase Dir)
  | DispatchJudge !(NonEmpty (SomeBase Dir))
  | DispatchListRules
  | DispatchExplain !RuleId

getSettings :: IO Settings
getSettings = runSettingsParser version "hopinion: enforce the code review standards"

instance HasParser Settings where
  settingsParser = parseSettings

parseSettings :: Parser Settings
parseSettings = withoutConfig $ do
  settingsDispatch <- parseDispatch
  -- Where the file is, never what is in it: nothing about a run is configured on
  -- a command line.
  --
  -- Named rather than found, because the commands over the code are not handed
  -- the repository: a package derivation is handed one package's subtree, and
  -- the project command is handed fact files and no source at all. The
  -- repository command is named it too, so that one way works for all of them.
  settingsHopinionFile <-
    optional
      ( setting
          [ help "The repository's hopinion.yaml",
            reader (maybeReader parseSomeFile),
            option,
            long "hopinion-file",
            metavar "FILE"
          ]
      )
  pure Settings {..}

parseDispatch :: Parser Dispatch
parseDispatch =
  commands
    [ command "package" "Check one package and write its facts" parsePackage,
      command "project" "Check a project from package facts" parseProject,
      command "repository" "Check the repository's files" parseRepository,
      command "judge" "Fail unless every report is clean" parseJudge,
      command "list-rules" "List the rules" (pure DispatchListRules),
      command "explain" "Explain a rule" parseExplain
    ]

parsePackage :: Parser Dispatch
parsePackage = do
  out <- parseReportOut
  hieDirs <- parseHieDirectories
  root <- parseSourceRoot
  dir <-
    setting
      [ help "The package directory",
        reader (maybeReader parseSomeDir),
        argument,
        metavar "DIR"
      ]
  pure (DispatchPackage root dir out hieDirs)

-- | Where a build put its @.hie@ output, so that a rule can ask what a splice
-- generated instead of guessing.
--
-- At least one, because hopinion only runs over code a build compiled. They
-- have to cover every module read, and each phase holds the run to it,
-- because a module a build left out reads exactly like a module there is
-- nothing to say about.
--
-- One package's, and the project phase reads them from that package's facts,
-- because a @.hie@ file does not say which package it came from.
parseHieDirectories :: Parser (NonEmpty (SomeBase Dir))
parseHieDirectories =
  someNonEmpty
    ( setting
        [ help "A directory of .hie and .hi files from -fwrite-ide-info",
          reader (maybeReader parseSomeDir),
          option,
          long "hie-directory",
          metavar "DIR"
        ]
    )

-- | Producing commands succeed whatever they find, so what they produced has to
-- go somewhere a later command can read and a person can look at: the facts, the
-- report as data, and the report as text.
parseReportOut :: Parser (SomeBase Dir)
parseReportOut =
  setting
    [ help "The output directory",
      reader (maybeReader parseSomeDir),
      option,
      long "out",
      metavar "DIR"
    ]

-- | At least one report, because judging nothing is the one way this command
-- can answer "clean" without having read anything. A caller that passes none
-- has wired something up wrong, and the reports it meant to hand over would
-- never be looked at.
parseJudge :: Parser Dispatch
parseJudge = do
  first <-
    setting
      [ help "A report directory from --out",
        reader (maybeReader parseSomeDir),
        argument,
        metavar "DIR"
      ]
  rest <-
    many
      ( setting
          [ help "Another report directory",
            reader (maybeReader parseSomeDir),
            argument,
            metavar "DIR"
          ]
      )
  pure (DispatchJudge (first :| rest))

parseProject :: Parser Dispatch
parseProject = do
  -- Read before the rest so that this block ends in a bind that is not also
  -- the last argument, which is the shape hlint asks to be written with <$>
  -- and ApplicativeDo cannot express.
  reportOut <- parseReportOut
  packageDirs <-
    many
      ( setting
          [ help "A package command's --out directory",
            reader (maybeReader parseSomeDir),
            option,
            long "package",
            metavar "DIR"
          ]
      )
  expected <-
    setting
      [ help "The packages that must be present, comma separated",
        reader str,
        option,
        long "expect-packages",
        metavar "NAMES"
      ]
  -- Facts carry repository-relative paths and the sources under Nix are
  -- per-package subtrees, so showing a finding against its code needs both
  -- halves of that mapping. Optional: without it the findings still print,
  -- with the position but no snippet.
  sources <-
    many
      ( setting
          [ help "A package's sources, to show findings against",
            reader (maybeReader sourceRootOf),
            option,
            long "source",
            metavar "PREFIX=DIR"
          ]
      )
  pure (DispatchProject packageDirs (T.splitOn "," (T.pack expected)) sources reportOut)

-- | The whole tree rather than a package's, since a rule about the repository
-- can ask for any file in it.
parseRepository :: Parser Dispatch
parseRepository = do
  out <- parseReportOut
  dir <-
    setting
      [ help "The repository's root directory",
        reader (maybeReader parseSomeDir),
        option,
        long "repository",
        metavar "DIR"
      ]
  pure (DispatchRepository dir out)

-- | A half that is not a path is refused here, rather than carried as text to
-- wherever would otherwise have to decide what it meant.
sourceRootOf :: String -> Maybe RawSourceRoot
sourceRootOf s = case break (== '=') s of
  (_, "") -> Nothing
  (prefix, _ : dir) -> do
    parsedDir <- parseSomeDir dir
    parsedPrefix <- parseRelDir prefix
    Just
      RawSourceRoot
        { rawSourceRootDir = parsedDir,
          rawSourceRootPrefix = Just parsedPrefix
        }

parseSourceRoot :: Parser RawSourceRoot
parseSourceRoot = do
  dir <-
    setting
      [ help "The directory reported paths are relative to",
        reader (maybeReader parseSomeDir),
        option,
        long "root",
        metavar "DIR"
      ]
  prefix <-
    optional
      ( setting
          [ help "A prefix for every reported path",
            reader (maybeReader parseRelDir),
            option,
            long "rel-prefix",
            metavar "DIR"
          ]
      )
  pure
    RawSourceRoot
      { rawSourceRootDir = dir,
        rawSourceRootPrefix = prefix
      }

parseExplain :: Parser Dispatch
parseExplain = do
  rid <-
    setting
      [ help "The rule to explain",
        reader (maybeReader (parseRuleId . T.pack)),
        argument,
        metavar "RULE-ID"
      ]
  pure (DispatchExplain rid)
