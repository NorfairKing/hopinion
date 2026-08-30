{-# LANGUAGE OverloadedStrings #-}

-- | The commands, and the one place that decides what an exit code means.
--
-- There are two of those, and only two: a command either produces a report or
-- judges one. Producing succeeds whatever is in the report, so that the report
-- survives as an artifact to look at; judging is what fails.
module Hopinion (hopinion, hopinionWith) where

import Control.Monad ((<=<))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Choices (choicesDisabled, noChoices, readChoicesFrom)
import Hopinion.Comment
import Hopinion.Facts
import Hopinion.OptParse
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule (Rule, RuleSet, ruleSet, withoutRules)
import Hopinion.Rule.Id (RuleId)
import Hopinion.Rule.Registry (builtinRules)
import Hopinion.Run
import Path (Abs, Dir, Path, parseRelDir, parseRelFile)
import Path.IO (resolveDir', resolveFile')
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)

-- | hopinion with the rules it ships with.
hopinion :: IO ()
hopinion = hopinionWith builtinRules

-- | hopinion with a rule set of your own, which is the whole of how a
-- repository adds rules: an executable that depends on this library, passes
-- @builtinRules ++ itsOwn@, and is what the check builders are pointed at.
--
-- Turning a rule off is not this. That is `hopinion.yaml` at the repository
-- root, so a repository that only wants fewer rules needs no executable of its
-- own.
hopinionWith :: [Rule] -> IO ()
hopinionWith rules = do
  -- Reports are drawn with box-drawing characters, and a Nix build runs under
  -- the C locale, where the default handle encoding cannot write them at all:
  -- the first finding would kill the tool instead of being reported.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  settings <- getSettings
  off <- disabledFor settings
  case off >>= \ids -> ruleSet rules [] >>= withoutRules ids of
    -- A rule set that cannot be built is a mistake in the executable, in the
    -- arguments, or in the repository's own file, and none of those is
    -- something to report about the code, so it goes to stderr and stops here.
    Left err -> do
      TIO.hPutStrLn stderr (T.concat ["hopinion: ", err])
      exitWith (ExitFailure 1)
    Right rs -> run rs settings

-- | Which rules this run is to leave alone, which is what the repository's file
-- says and nothing else. There is no flag for it, so the answer cannot differ
-- between the shell and the build.
--
-- Only for the commands that are handed no repository and so have to be told
-- where the file is; `check` is handed one and finds it for itself in
-- 'runCheck'.
disabledFor :: Settings -> IO (Either Text [RuleId])
disabledFor settings = do
  told <- case settingHopinionFile settings of
    Nothing -> pure (Right noChoices)
    Just named -> readChoicesFrom =<< resolveFile' named
  pure (choicesDisabled <$> told)

run :: RuleSet -> Settings -> IO ()
run rs settings =
  case settingDispatch settings of
    DispatchCheck root hieDirs -> do
      absRoot <- absolutise root
      absHie <- hieDirectoriesOf hieDirs
      report <- emit rs settings [absRoot] Nothing =<< runCheck rs absHie absRoot
      -- The development loop is a decider, because a person running it wants
      -- the shell to know the answer.
      exitWith (verdict report)
    DispatchPackage root dir out hieDirs -> do
      absRoot <- absolutise root
      absDir <- resolveDir' dir
      absOut <- traverse resolveDir' out
      absHie <- hieDirectoriesOf hieDirs
      report <- runPackageCommand rs absHie absRoot absDir absOut
      _ <- emit rs settings [absRoot] absOut report
      pure ()
    DispatchProject packageDirs expected sources out hieDirs -> do
      roots <- traverse absolutise sources
      absPackageDirs <- traverse resolveDir' packageDirs
      absOut <- traverse resolveDir' out
      absHie <- hieDirectoriesOf hieDirs
      report <- runProjectCommand rs absHie absPackageDirs expected absOut
      _ <- emit rs settings roots absOut report
      pure ()
    DispatchModule file extensions component dump -> do
      relFile <- parseRelFile file
      facts <- factsForFile rs relFile extensions component
      case dump of
        NoDumpComments -> pure ()
        DumpComments -> mapM_ (TIO.putStrLn . renderComment) (moduleContextComments facts)
      -- The module command reports paths exactly as it was given them, so the
      -- working directory is what they are relative to.
      root <- resolveDir' "."
      report <-
        emit
          rs
          settings
          [SourceRoot {sourceRootDir = root, sourceRootPrefix = Nothing}]
          Nothing
          (runModuleLayer rs facts)
      exitWith (verdict report)
    DispatchJudge dirs -> do
      results <- traverse (readReportFrom <=< resolveDir') dirs
      case sequence results of
        Left err -> do
          TIO.hPutStrLn stderr (T.concat ["hopinion: ", err])
          exitWith (ExitFailure 1)
        Right reports -> do
          mapM_ (TIO.hPutStr stderr . snd) reports
          exitWith (verdict (foldMap fst reports))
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

-- | The artifact trees as typed, resolved against the working directory like
-- every other path a person can write on a command line.
hieDirectoriesOf :: [FilePath] -> IO HieDirectories
hieDirectoriesOf dirs = HieDirectories <$> traverse resolveDir' dirs

-- | Resolve a source root as typed against the working directory, which is the
-- one place that turns what a person wrote into a path the rest of the tool can
-- join and compare.
absolutise :: RawSourceRoot -> IO SourceRoot
absolutise raw = do
  dir <- resolveDir' (rawSourceRootDir raw)
  prefix <- traverse parseRelDir (rawSourceRootPrefix raw)
  pure SourceRoot {sourceRootDir = dir, sourceRootPrefix = prefix}

-- | Say what was found, write it where it was asked for, and hand back what was
-- said, which is the report to judge: reading the sources can add complaints of
-- its own, and judging the report that came in would miss them.
--
-- Findings go to stderr, as a compiler's do, so that a caller capturing the
-- tool's ordinary output gets the statistics and not the diagnostics.
emit :: RuleSet -> Settings -> [SourceRoot] -> Maybe (Path Abs Dir) -> RunReport -> IO RunReport
emit rs settings roots reportOut incoming = do
  (sources, missing) <- sourcesForReport roots incoming
  let report = incoming <> complaintsReport missing
  printReport rs stderr sources report
  case settingStats settings of
    NoStats -> pure ()
    WithStats -> TIO.putStr (renderStats report)
  case reportOut of
    Nothing -> pure ()
    Just dir -> writeReportTo rs dir sources report
  pure report

renderComment :: CommentFact -> T.Text
renderComment cf =
  T.concat
    [ relPathText (spanFile (commentFactSpan cf)),
      ":",
      T.pack (show (positionLine (spanStart (commentFactSpan cf)))),
      ":",
      T.pack (show (positionCol (spanStart (commentFactSpan cf)))),
      ": ",
      T.pack (show (commentFactStyle cf)),
      " ",
      T.pack (show (commentFactAttachment cf)),
      " ",
      T.pack (show (commentFactText cf))
    ]
