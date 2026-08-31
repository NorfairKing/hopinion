{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands, and the one place that decides what an exit code means.
module Hopinion (hopinion, hopinionWith) where

import Hopinion.OptParse
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule (Rule, RuleSet, renderRuleSetError, ruleSet)
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run
import Path (SomeBase (..), (</>))
import Path.IO (getCurrentDir, resolveDir')
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import Text.Colour (chunk, fore, red)
import Text.Colour.Term (hPutChunksLocale, putChunksLocale)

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
  dispatch <- getDispatch
  case ruleSet rules [] of
    -- A rule set that cannot be built is a mistake in the executable rather
    -- than something to report about the code, so it goes to stderr and stops
    -- here.
    Left err -> do
      hPutChunksLocale stderr (fore red (chunk "hopinion: ") : renderRuleSetError err ++ [chunk "\n"])
      exitWith (ExitFailure 1)
    Right rs -> run rs dispatch

run :: RuleSet -> Dispatch -> IO ()
run rs = \case
  DispatchCheck root -> do
    absRoot <- absolutise root
    complaints <- emit rs [absRoot] =<< runCheck rs absRoot
    exitWith (verdict complaints)
  DispatchModule relFile extensions component -> do
    -- The module command reports paths exactly as it was given them, so the
    -- working directory is what they are relative to.
    root <- resolveDir' "."
    complaints <-
      emit
        rs
        [SourceRoot {sourceRootDir = root, sourceRootPrefix = Nothing}]
        =<< runModuleCommand rs relFile extensions component
    exitWith (verdict complaints)
  DispatchListRules -> putChunksLocale (listRules rs)
  DispatchExplain rid -> case explainRule rs rid of
    Explained cs -> putChunksLocale cs
    NoRuleCalled cs -> do
      hPutChunksLocale stderr cs
      exitWith (ExitFailure 1)

-- | One code for "there is something to answer for" and one for "there is not".
-- Which kind of complaint it is belongs in the report, where it can be read,
-- rather than in a number that has to be looked up.
verdict :: Complaints -> ExitCode
verdict complaints = if isClean complaints then ExitSuccess else ExitFailure 1

-- | Resolve a source root as typed against the working directory, which is the
-- one place that turns what a person wrote into a path the rest of the tool can
-- join and compare.
absolutise :: RawSourceRoot -> IO SourceRoot
absolutise raw = do
  dir <- case rawSourceRootDir raw of
    Abs d -> pure d
    Rel d -> (</> d) <$> getCurrentDir
  pure SourceRoot {sourceRootDir = dir, sourceRootPrefix = rawSourceRootPrefix raw}

-- | Say what was found, and hand back what was said, which is what to judge:
-- reading the sources can add complaints of its own, and judging what came in
-- would miss them.
--
-- Findings go to stderr, as a compiler's do, so that a caller capturing the
-- tool's ordinary output gets none of the diagnostics.
emit :: RuleSet -> [SourceRoot] -> Complaints -> IO Complaints
emit rs roots incoming = do
  (sources, missing) <- sourcesForReport roots incoming
  let complaints = incoming <> missing
  printReport rs stderr sources complaints
  pure complaints
