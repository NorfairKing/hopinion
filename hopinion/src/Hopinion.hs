{-# LANGUAGE OverloadedStrings #-}

-- | The commands, and the one place that decides what an exit code means.
module Hopinion (hopinion, hopinionWith) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.OptParse
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule (Rule, RuleSet, ruleSet)
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run
import Path (parseRelDir, parseRelFile)
import Path.IO (resolveDir')
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)

-- | hopinion with the rules it ships with.
hopinion :: IO ()
hopinion = hopinionWith builtinRules

-- | hopinion with a rule set of your own, which is the whole of how a
-- repository adds rules: an executable that depends on this library and passes
-- @builtinRules ++ itsOwn@.
hopinionWith :: [Rule] -> IO ()
hopinionWith rules = do
  -- Reports are drawn with box-drawing characters, and a Nix build runs under
  -- the C locale, where the default handle encoding cannot write them at all:
  -- the first finding would kill the tool instead of being reported.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  settings <- getSettings
  case ruleSet rules [] of
    -- A rule set that cannot be built is a mistake in the executable rather
    -- than something to report about the code, so it goes to stderr and stops
    -- here.
    Left err -> do
      TIO.hPutStrLn stderr (T.concat ["hopinion: ", err])
      exitWith (ExitFailure 1)
    Right rs -> run rs settings

run :: RuleSet -> Settings -> IO ()
run rs settings =
  case settingDispatch settings of
    DispatchCheck root -> do
      absRoot <- absolutise root
      report <- emit rs settings [absRoot] =<< runCheck rs absRoot
      exitWith (verdict report)
    DispatchModule file extensions component -> do
      relFile <- parseRelFile file
      -- The module command reports paths exactly as it was given them, so the
      -- working directory is what they are relative to.
      root <- resolveDir' "."
      report <-
        emit
          rs
          settings
          [SourceRoot {sourceRootDir = root, sourceRootPrefix = Nothing}]
          =<< runModuleCommand rs relFile extensions component
      exitWith (verdict report)
    DispatchListRules -> TIO.putStr (listRules rs)
    DispatchExplain rid -> case explainRule rs rid of
      Explained t -> TIO.putStr t
      NoRuleCalled t -> do
        TIO.hPutStr stderr t
        exitWith (ExitFailure 1)

-- | One code for "there is something to answer for" and one for "there is not".
-- Which kind of complaint it is belongs in the report, where it can be read,
-- rather than in a number that has to be looked up.
verdict :: RunReport -> ExitCode
verdict report = if isClean report then ExitSuccess else ExitFailure 1

-- | Resolve a source root as typed against the working directory, which is the
-- one place that turns what a person wrote into a path the rest of the tool can
-- join and compare.
absolutise :: RawSourceRoot -> IO SourceRoot
absolutise raw = do
  dir <- resolveDir' (rawSourceRootDir raw)
  prefix <- traverse parseRelDir (rawSourceRootPrefix raw)
  pure SourceRoot {sourceRootDir = dir, sourceRootPrefix = prefix}

-- | Say what was found, and hand back what was said, which is the report to
-- judge: reading the sources can add complaints of its own, and judging the
-- report that came in would miss them.
--
-- Findings go to stderr, as a compiler's do, so that a caller capturing the
-- tool's ordinary output gets the statistics and not the diagnostics.
emit :: RuleSet -> Settings -> [SourceRoot] -> RunReport -> IO RunReport
emit rs settings roots incoming = do
  (sources, missing) <- sourcesForReport roots incoming
  let report = incoming <> complaintsReport missing
  printReport rs stderr sources report
  case settingStats settings of
    NoStats -> pure ()
    WithStats -> TIO.putStr (renderStats report)
  pure report
