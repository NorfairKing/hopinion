{-# LANGUAGE LambdaCase #-}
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

hopinion :: IO ()
hopinion = do
  settings <- getSettings
  case settingDispatch settings of
    DispatchCheck root -> emit settings =<< runCheck =<< absolutise root
    DispatchAnnotate root -> do
      absRoot <- absolutise root
      (report, inserted) <- runAnnotate absRoot
      TIO.putStrLn (T.pack (unwords ["Inserted", show inserted, "suppressions."]))
      emit settings report {runReportFindings = []}
    DispatchPackage root dir factsOut factsOnly -> do
      absRoot <- absolutise root
      absDir <- makeAbsolute dir
      emit settings =<< runPackageCommand absRoot absDir factsOut factsOnly
    DispatchProject factFiles expected -> emit settings =<< runProjectCommand factFiles expected
    DispatchModule file extensions component dump -> do
      facts <- factsForFile file extensions component
      case dump of
        NoDumpComments -> pure ()
        DumpComments -> mapM_ (TIO.putStrLn . renderComment) (moduleFactsComments facts)
      emit settings (runModuleLayer facts)
    DispatchListRules -> TIO.putStr listRules
    DispatchExplain rid -> TIO.putStr (explainRule rid)

absolutise :: SourceRoot -> IO SourceRoot
absolutise root = do
  dir <- makeAbsolute (sourceRootDir root)
  pure root {sourceRootDir = dir}

emit :: Settings -> RunReport -> IO ()
emit settings report = do
  TIO.putStr (renderReport report)
  case settingStats settings of
    NoStats -> pure ()
    WithStats -> TIO.putStr (renderStats report)
  exitWith (exitCodeFor report)

renderComment :: CommentFact -> T.Text
renderComment cf =
  T.concat
    [ relPathText (locFile (spanStart (commentFactSpan cf))),
      ":",
      T.pack (show (locLine (spanStart (commentFactSpan cf)))),
      ":",
      T.pack (show (locCol (spanStart (commentFactSpan cf)))),
      ": ",
      T.pack (show (commentFactStyle cf)),
      " ",
      T.pack (show (commentFactAttachment cf)),
      " ",
      T.pack (show (commentFactText cf))
    ]
