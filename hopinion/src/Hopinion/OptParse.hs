{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hopinion.OptParse
  ( Settings (..),
    Dispatch (..),
    Stats (..),
    DumpComments (..),
    RawSourceRoot (..),
    getSettings,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts (ComponentKind (..), componentKindText, parseComponentKind)
import Hopinion.Rule.Id (RuleId, parseRuleId)
import OptEnvConf
import Paths_hopinion (version)

data Settings = Settings
  { settingDispatch :: !Dispatch,
    settingStats :: !Stats,
    -- | Where the repository says which rules it has decided against, when the
    -- command was given a package rather than a repository and so cannot look
    -- beside it.
    settingHopinionFile :: !(Maybe FilePath)
  }

-- | What the run counted as well as what it complained about, which is what
-- says whether a rule is quiet because the code is clean or quiet because
-- nothing ran over it. A first-class option rather than a debug flag.
data Stats
  = NoStats
  | WithStats
  deriving stock (Show, Eq)

-- | A source root as it was typed, before anything has looked at the disk.
-- Resolving it to an absolute directory is IO, and a parser is not the place
-- for that, so the command layer does it.
data RawSourceRoot = RawSourceRoot
  { rawSourceRootDir :: !FilePath,
    rawSourceRootPrefix :: !(Maybe FilePath)
  }
  deriving stock (Show, Eq)

data Dispatch
  = DispatchCheck !RawSourceRoot ![FilePath]
  | DispatchPackage !RawSourceRoot !FilePath !(Maybe FilePath) ![FilePath]
  | DispatchProject ![FilePath] ![Text] ![RawSourceRoot] !(Maybe FilePath) ![FilePath]
  | DispatchModule !FilePath ![Text] !ComponentKind !DumpComments
  | DispatchJudge !(NonEmpty FilePath)
  | DispatchListRules
  | DispatchExplain !RuleId

data DumpComments
  = NoDumpComments
  | DumpComments
  deriving stock (Show, Eq)

getSettings :: IO Settings
getSettings = runSettingsParser version "hopinion: enforce the code review standards"

instance HasParser Settings where
  settingsParser = parseSettings

parseSettings :: Parser Settings
parseSettings = withoutConfig $ do
  settingDispatch <- parseDispatch
  settingStats <-
    setting
      [ help "Report findings per rule, and what was not read",
        switch WithStats,
        long "stats",
        value NoStats
      ]
  -- Where the file is, never what is in it: nothing about a run is configured on
  -- a command line.
  --
  -- For the two commands that cannot find it. A package derivation is handed one
  -- package's subtree, and the project command is handed fact files and no
  -- source at all; @check@ is handed the repository and looks beside it.
  settingHopinionFile <-
    optional
      ( setting
          [ help "The repository's hopinion.yaml, for a command that was given a package rather than a repository",
            reader str,
            option,
            long "hopinion-file",
            metavar "FILE"
          ]
      )
  pure Settings {..}

parseDispatch :: Parser Dispatch
parseDispatch =
  commands
    [ command "check" "Check a whole project in one process" (parseRepository DispatchCheck),
      command "module" "Check one module, for an editor or for debugging" parseModule,
      command "package" "Check one package and write its facts" parsePackage,
      command "project" "Check a project from package facts alone" parseProject,
      command "judge" "Fail if any of these reports has something to answer for" parseJudge,
      command "list-rules" "Print every rule with its level and class" (pure DispatchListRules),
      command "explain" "Print a rule's text and where it comes from" parseExplain
    ]

-- | Both commands take a repository and the artifacts of building it, if there
-- are any. The prefix is empty because a repository is what reported paths are
-- already relative to; only a build that sees one package's subtree in
-- isolation needs one.
parseRepository :: (RawSourceRoot -> [FilePath] -> Dispatch) -> Parser Dispatch
parseRepository f = do
  hieDirs <- parseHieDirectories
  dir <-
    setting
      [ help "The repository root",
        reader str,
        argument,
        metavar "DIR",
        value "."
      ]
  pure (f RawSourceRoot {rawSourceRootDir = dir, rawSourceRootPrefix = Nothing} hieDirs)

parsePackage :: Parser Dispatch
parsePackage = do
  out <- parseReportOut
  hieDirs <- parseHieDirectories
  root <- parseSourceRoot
  dir <-
    setting
      [ help "The package directory",
        reader str,
        argument,
        metavar "DIR"
      ]
  pure (DispatchPackage root dir out hieDirs)

-- | Where a build put its @.hie@ output, so that a rule can ask what a splice
-- generated instead of guessing.
--
-- Passing none is allowed, which is what the module command and a run over a
-- tree nobody compiled do. Passing any is a promise that they cover every
-- module read, and the project phase holds the run to it, because a module a
-- build left out reads exactly like a module there is nothing to say about.
parseHieDirectories :: Parser [FilePath]
parseHieDirectories =
  many
    ( setting
        [ help "A directory of .hie files, as a build with -fwrite-ide-info leaves behind. Given any, they must cover every module",
          reader str,
          option,
          long "hie-directory",
          metavar "DIR"
        ]
    )

-- | Producing commands succeed whatever they find, so what they produced has to
-- go somewhere a later command can read and a person can look at: the facts, the
-- report as data, and the report as text.
parseReportOut :: Parser (Maybe FilePath)
parseReportOut =
  optional
    ( setting
        [ help "A directory to write this run's facts and report to",
          reader str,
          option,
          long "out",
          metavar "DIR"
        ]
    )

-- | At least one report, because judging nothing is the one way this command
-- can answer "clean" without having read anything. A caller that passes none
-- has wired something up wrong, and the reports it meant to hand over would
-- never be looked at.
parseJudge :: Parser Dispatch
parseJudge = do
  first <-
    setting
      [ help "A report directory, as written by --report-out",
        reader str,
        argument,
        metavar "DIR"
      ]
  rest <-
    many
      ( setting
          [ help "Another report directory",
            reader str,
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
  hieDirs <- parseHieDirectories
  packageDirs <-
    many
      ( setting
          [ help "A package's output directory, as written by the package command",
            reader str,
            option,
            long "package",
            metavar "DIR"
          ]
      )
  expected <-
    setting
      [ help "The packages that must be present, comma separated. A missing one is an error, never an empty set",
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
          [ help "Where a package's sources are, as PREFIX=DIR, so that findings can be shown against the code",
            reader (maybeReader sourceRootOf),
            option,
            long "source",
            metavar "PREFIX=DIR"
          ]
      )
  pure (DispatchProject packageDirs (T.splitOn "," (T.pack expected)) sources reportOut hieDirs)

sourceRootOf :: String -> Maybe RawSourceRoot
sourceRootOf s = case break (== '=') s of
  (_, "") -> Nothing
  (prefix, _ : dir) -> Just RawSourceRoot {rawSourceRootDir = dir, rawSourceRootPrefix = Just prefix}

parseModule :: Parser Dispatch
parseModule = do
  file <-
    setting
      [ help "The module to check",
        reader str,
        argument,
        metavar "FILE"
      ]
  extensions <-
    many
      ( setting
          [ help "An extension the module's cabal component enables by default",
            reader str,
            option,
            long "extension",
            metavar "EXTENSION"
          ]
      )
  component <-
    setting
      [ help "Which sort of component the module belongs to",
        reader (maybeReader (parseComponentKind . T.pack)),
        option,
        long "component",
        metavar (T.unpack (T.intercalate "|" (map componentKindText [minBound .. maxBound]))),
        value ComponentLib
      ]
  dump <-
    setting
      [ help "Print every comment with its attachment",
        switch DumpComments,
        long "dump-comments",
        value NoDumpComments
      ]
  pure (DispatchModule file (map T.pack extensions) component dump)

parseSourceRoot :: Parser RawSourceRoot
parseSourceRoot = do
  dir <-
    setting
      [ help "The directory reported paths are computed against",
        reader str,
        option,
        long "root",
        metavar "DIR",
        value "."
      ]
  prefix <-
    setting
      [ help "Prepended to every reported path, for a build that sees one package's subtree in isolation",
        reader str,
        option,
        long "rel-prefix",
        metavar "DIR",
        value ""
      ]
  pure RawSourceRoot {rawSourceRootDir = dir, rawSourceRootPrefix = if null prefix then Nothing else Just prefix}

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
