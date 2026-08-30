{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hopinion.OptParse
  ( Settings (..),
    Dispatch (..),
    Stats (..),
    RawSourceRoot (..),
    getSettings,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts (ComponentKind (..), componentKindText, parseComponentKind)
import Hopinion.Rule.Id (RuleId, parseRuleId)
import OptEnvConf
import Paths_hopinion (version)

data Settings = Settings
  { settingDispatch :: !Dispatch,
    settingStats :: !Stats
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
  = DispatchCheck !RawSourceRoot
  | DispatchModule !FilePath ![Text] !ComponentKind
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
  pure Settings {..}

parseDispatch :: Parser Dispatch
parseDispatch =
  commands
    [ command "check" "Check a whole project in one process" parseCheck,
      command "module" "Check one module, for an editor or for debugging" parseModule,
      command "list-rules" "Print every rule with its class" (pure DispatchListRules),
      command "explain" "Print a rule's text and where it comes from" parseExplain
    ]

-- | The prefix is empty because a repository is what reported paths are already
-- relative to.
parseCheck :: Parser Dispatch
parseCheck = do
  dir <-
    setting
      [ help "The repository root",
        reader str,
        argument,
        metavar "DIR",
        value "."
      ]
  pure (DispatchCheck RawSourceRoot {rawSourceRootDir = dir, rawSourceRootPrefix = Nothing})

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
  pure (DispatchModule file (map T.pack extensions) component)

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
