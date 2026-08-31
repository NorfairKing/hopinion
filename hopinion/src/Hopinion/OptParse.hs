{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Hopinion.OptParse
  ( Dispatch (..),
    RawSourceRoot (..),
    getDispatch,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts (ComponentKind (..), componentKindText, parseComponentKind)
import Hopinion.Rule.Id (RuleId, parseRuleId)
import OptEnvConf
import Path (Dir, File, Path, Rel, SomeBase (..), parseRelFile, parseSomeDir, reldir)
import Paths_hopinion (version)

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
  deriving (Show, Eq)

data Dispatch
  = DispatchCheck !RawSourceRoot
  | DispatchModule !(Path Rel File) ![Text] !ComponentKind
  | DispatchListRules
  | DispatchExplain !RuleId

getDispatch :: IO Dispatch
getDispatch = runSettingsParser version "hopinion: enforce the code review standards"

instance HasParser Dispatch where
  settingsParser = withoutConfig parseDispatch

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
        reader (maybeReader parseSomeDir),
        argument,
        metavar "DIR",
        value (Rel [reldir|.|])
      ]
  pure (DispatchCheck RawSourceRoot {rawSourceRootDir = dir, rawSourceRootPrefix = Nothing})

parseModule :: Parser Dispatch
parseModule = do
  file <-
    setting
      [ help "The module to check, as a path relative to the directory hopinion runs in, because that is what its findings are reported against",
        reader (maybeReader parseRelFile),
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
