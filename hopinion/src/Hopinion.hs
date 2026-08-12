{-# LANGUAGE OverloadedStrings #-}

-- | The commands, and the one place that decides what an exit code means.
--
-- There are two of those, and only two: a command either produces a report or
-- judges one. Producing succeeds whatever is in the report, so that the report
-- survives as an artifact to look at; judging is what fails.
module Hopinion (hopinion) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Comment
import Hopinion.Facts
import Hopinion.OptParse
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Run
import Path (parseRelDir, parseRelFile)
import Path.IO (resolveDir')
import System.Exit (ExitCode (..), exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)

hopinion :: IO ()
hopinion = do
  -- Reports are drawn with box-drawing characters, and a Nix build runs under
  -- the C locale, where the default handle encoding cannot write them at all:
  -- the first finding would kill the tool instead of being reported.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  settings <- getSettings
  case settingDispatch settings of
    DispatchCheck root hieDirs -> do
      absRoot <- absolutise root
      report <- emit settings [absRoot] Nothing =<< runCheck (HieDirectories hieDirs) absRoot
      -- The development loop is a decider, because a person running it wants
      -- the shell to know the answer.
      exitWith (verdict report)
    DispatchAnnotate root hieDirs -> do
      absRoot <- absolutise root
      (report, inserted) <- runAnnotate (HieDirectories hieDirs) absRoot
      TIO.putStrLn (T.pack (unwords ["Inserted", show inserted, "suppressions."]))
      _ <- emit settings [absRoot] Nothing (statsReport (runReportStats report))
      pure ()
    DispatchPackage root dir out hieDirs -> do
      absRoot <- absolutise root
      absDir <- resolveDir' dir
      report <- runPackageCommand (HieDirectories hieDirs) absRoot absDir out
      _ <- emit settings [absRoot] out report
      pure ()
    DispatchProject packageDirs expected sources out hieDirs -> do
      roots <- traverse absolutise sources
      report <- runProjectCommand (HieDirectories hieDirs) packageDirs expected out
      _ <- emit settings roots out report
      pure ()
    DispatchModule file extensions component dump -> do
      relFile <- parseRelFile file
      facts <- factsForFile relFile extensions component
      case dump of
        NoDumpComments -> pure ()
        DumpComments -> mapM_ (TIO.putStrLn . renderComment) (moduleContextComments facts)
      -- The module command reports paths exactly as it was given them, so the
      -- working directory is what they are relative to.
      root <- resolveDir' "."
      report <-
        emit
          settings
          [SourceRoot {sourceRootDir = root, sourceRootPrefix = Nothing}]
          Nothing
          (runModuleLayer facts)
      exitWith (verdict report)
    DispatchJudge dirs -> do
      results <- traverse readReportFrom dirs
      case sequence results of
        Left err -> do
          TIO.hPutStrLn stderr (T.concat ["hopinion: ", err])
          exitWith (ExitFailure 1)
        Right reports -> do
          mapM_ (TIO.hPutStr stderr . snd) reports
          exitWith (verdict (mconcat (map fst reports)))
    DispatchListRules -> TIO.putStr listRules
    DispatchExplain rid -> TIO.putStr (explainRule rid)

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

-- | Say what was found, write it where it was asked for, and hand back what was
-- actually said, which is the report to judge.
--
-- Reading the sources can add complaints of its own, so the report that goes
-- out is not always the report that came in, and judging the one that came in
-- would miss them.
--
-- Findings go to stderr, as a compiler's do, so that a caller capturing the
-- tool's ordinary output gets the statistics and not the diagnostics.
emit :: Settings -> [SourceRoot] -> Maybe FilePath -> RunReport -> IO RunReport
emit settings roots reportOut incoming = do
  (sources, missing) <- sourcesForReport roots incoming
  let report = incoming <> complaintsReport missing
  printReport stderr sources report
  case settingStats settings of
    NoStats -> pure ()
    WithStats -> TIO.putStr (renderStats report)
  case reportOut of
    Nothing -> pure ()
    Just dir -> writeReportTo dir sources report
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
