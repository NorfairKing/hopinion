{-# LANGUAGE OverloadedStrings #-}

module Hopinion (hopinion) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Facts
import Hopinion.OptParse
import Hopinion.Project (SourceRoot (..))
import Hopinion.Report
import Hopinion.Run
import System.Directory (makeAbsolute)
import System.Exit (exitWith)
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
    DispatchCheck root -> do
      absRoot <- absolutise root
      emit settings [absRoot] =<< runCheck absRoot
    DispatchAnnotate root -> do
      absRoot <- absolutise root
      (report, inserted) <- runAnnotate absRoot
      TIO.putStrLn (T.pack (unwords ["Inserted", show inserted, "suppressions."]))
      emit settings [absRoot] report {runReportFindings = []}
    DispatchPackage root dir factsOut factsOnly -> do
      absRoot <- absolutise root
      absDir <- makeAbsolute dir
      emit settings [absRoot] =<< runPackageCommand absRoot absDir factsOut factsOnly
    DispatchProject factFiles expected sources ->
      emit settings sources =<< runProjectCommand factFiles expected
    DispatchModule file extensions component dump -> do
      facts <- factsForFile file extensions component
      case dump of
        NoDumpComments -> pure ()
        DumpComments -> mapM_ (TIO.putStrLn . renderComment) (moduleFactsComments facts)
      -- The module command reports paths exactly as it was given them, so the
      -- working directory is what they are relative to.
      emit settings [SourceRoot {sourceRootDir = ".", sourceRootPrefix = ""}] (runModuleLayer facts)
    DispatchListRules -> TIO.putStr listRules
    DispatchExplain rid -> TIO.putStr (explainRule rid)

absolutise :: SourceRoot -> IO SourceRoot
absolutise root = do
  dir <- makeAbsolute (sourceRootDir root)
  pure root {sourceRootDir = dir}

-- | Findings go to stderr, as a compiler's do, so that a caller capturing the
-- tool's ordinary output gets the statistics and not the diagnostics.
emit :: Settings -> [SourceRoot] -> RunReport -> IO ()
emit settings roots report = do
  sources <- sourcesForReport roots report
  printReport stderr sources report
  case settingStats settings of
    NoStats -> pure ()
    WithStats -> TIO.putStr (renderStats report)
  exitWith (exitCodeFor report)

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
