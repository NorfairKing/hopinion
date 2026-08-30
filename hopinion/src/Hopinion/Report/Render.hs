{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a person reads: a report drawn against the code it points at.
--
-- Separate from the report itself because rendering needs the source and
-- judging does not: a command that reads a report file to decide whether it is
-- clean has no source to hand. 'SourceMap' makes that dependency explicit, so a
-- caller who cannot supply the source says so rather than silently rendering
-- reports with nothing under them.
module Hopinion.Report.Render
  ( SourceMap (..),
    emptySourceMap,
    reportFiles,
    renderReport,
    printReport,
    sourcesForReport,
  )
where

import Control.Monad (filterM)
import Data.Either (lefts, rights)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Validity
import Data.Validity.Containers ()
import qualified Error.Diagnose as D
import GHC.Generics (Generic)
import Hopinion.Facts
import Hopinion.Project (SourceRoot, readSource, sourceFileIn)
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Path (toFilePath)
import Path.IO (doesFileExist)
import Prettyprinter (defaultLayoutOptions, layoutPretty, unAnnotate)
import Prettyprinter.Render.Text (renderStrict)
import System.IO (Handle, hIsTerminalDevice)

-- | The text of every file a report points into, which is what turns a
-- position into something a reader can look at.
newtype SourceMap = SourceMap (M.Map RelPath Text)
  deriving stock (Show, Eq, Generic)

instance Validity SourceMap

emptySourceMap :: SourceMap
emptySourceMap = SourceMap M.empty

-- | The files a caller has to read for 'renderReport' to have anything to show.
reportFiles :: RunReport -> [RelPath]
reportFiles report =
  nub (mapMaybe (fmap spanFile . complaintSpan) (complaintList (runReportComplaints report)))

-- | Where a complaint is, when it is anywhere. A failure is the one that is
-- not: there is no code to point at.
complaintSpan :: Complaint -> Maybe Span
complaintSpan = \case
  ComplaintFinding f -> Just (findingSpan f)
  ComplaintFailure _ -> Nothing

-- | Deterministic and free of escape sequences, which is both what a test can
-- assert on and what belongs in a build log.
renderReport :: RuleSet -> SourceMap -> RunReport -> Text
renderReport rs sources report =
  if isClean report then "" else rendered
  where
    rendered =
      T.snoc
        ( renderStrict
            ( layoutPretty
                defaultLayoutOptions
                (unAnnotate (D.prettyDiagnostic D.WithUnicode (D.TabSize 2) (diagnosticFor rs sources report)))
            )
        )
        '\n'

-- | Coloured when a person is looking, plain when the output is being
-- captured. Dropping the colour is not enough: the styled renderer still emits
-- a reset sequence around every character.
printReport :: RuleSet -> Handle -> SourceMap -> RunReport -> IO ()
printReport rs handle sources report
  | isClean report = pure ()
  | otherwise = do
      isTerminal <- hIsTerminalDevice handle
      if isTerminal
        then D.printDiagnostic handle D.WithUnicode (D.TabSize 2) D.defaultStyle (diagnosticFor rs sources report)
        else TIO.hPutStr handle (renderReport rs sources report)

diagnosticFor :: RuleSet -> SourceMap -> RunReport -> D.Diagnostic String
diagnosticFor rs sm@(SourceMap sources) report =
  foldl' D.addReport withFiles (reportsIn rs sm report)
  where
    withFiles =
      foldl'
        (\d (rp, contents) -> D.addFile d (T.unpack (relPathText rp)) (T.unpack contents))
        mempty
        (M.toList sources)

-- | Everything the run has to say, in the order a reader wants it: what the
-- tool could not do, then what is wrong with the code, then what is wrong with
-- the suppressions written about it.
reportsIn :: RuleSet -> SourceMap -> RunReport -> [D.Report String]
reportsIn rs sources report = map (complaintReport rs sources) (sortOn ordering (complaintList (runReportComplaints report)))
  where
    -- Findings among themselves are in source order, which is how a reader
    -- walks a file.
    ordering :: Complaint -> (Int, Maybe Span)
    ordering c = case c of
      ComplaintFailure _ -> (0, Nothing)
      ComplaintFinding _ -> (2, complaintSpan c)

complaintReport :: RuleSet -> SourceMap -> Complaint -> D.Report String
complaintReport rs sources = \case
  ComplaintFailure t -> failureReport t
  ComplaintFinding f -> findingReport rs sources f

-- | A caller must be able to tell "the code is bad" from "the tool could not
-- tell", so a failure carries no position: there is no code to point at.
failureReport :: Text -> D.Report String
failureReport t = D.Err (Just "HOPINION_FAILED") (T.unpack t) [] []

-- | The rule id is the code, because it is also what a reader has to type to
-- suppress the finding. The line from the standards goes under the marker, so
-- that the answer to "says who" is next to the code.
--
-- A finding whose rule this set does not have still says what it found and
-- where: that is a report from another rule set being drawn by this one, and
-- only what the standards say about it is missing.
findingReport :: RuleSet -> SourceMap -> Finding -> D.Report String
findingReport rs sources f =
  let rid = T.unpack (ruleIdText (findingRule f))
   in case ruleFor rs (findingRule f) of
        Nothing ->
          D.Err
            (Just rid)
            (T.unpack (findingMessage f))
            [(positionOf sources (findingSpan f), D.This "reported here")]
            [D.Note (unwords ["This run has no rule called", rid ++ ", so what it asks for cannot be shown."])]
        Just rule ->
          D.Err
            (Just rid)
            (T.unpack (findingMessage f))
            [(positionOf sources (findingSpan f), D.This (T.unpack (guideRefSection (ruleGuide rule))))]
            [ D.Note (unwords ["From", T.unpack (guideRefFile (ruleGuide rule)) ++ ".", T.unpack (ruleText rule)]),
              D.Note (T.unpack (ruleWhy rule))
            ]

-- | GHC's end column is one past the last character, which is exactly what
-- diagnose underlines up to.
--
-- A span that starts and ends in one place underlines nothing, which is what a
-- whole-file span is, so it is widened to cover the first line. Widened here
-- rather than where the span is made, because the line length is a property of
-- the source and only the renderer has it.
positionOf :: SourceMap -> Span -> D.Position
positionOf sources sp =
  D.Position
    { D.begin = (positionLine (spanStart sp), positionCol (spanStart sp)),
      D.end =
        if spanStart sp == spanEnd sp
          then (positionLine (spanStart sp), endOfLine sources (spanFile sp) (positionLine (spanStart sp)))
          else (positionLine (spanEnd sp), positionCol (spanEnd sp)),
      D.file = T.unpack (relPathText (spanFile sp))
    }

-- | One past the last character of a line, or one past the start when the line
-- is not there to measure.
endOfLine :: SourceMap -> RelPath -> Int -> Int
endOfLine (SourceMap sources) rp line =
  case M.lookup rp sources of
    Nothing -> 2
    Just contents -> case drop (line - 1) (T.lines contents) of
      (l : _) -> T.length l + 1
      [] -> 2

-- | A report as an artifact: the data, and the rendering.
--
-- The rendering is written by whoever has the source rather than by whatever
-- judges the report later, because rendering needs the source.
--
-- | The source of every file the report points into, and a complaint for every
-- file the roots given do not account for.
--
-- One root per package, because the project layer runs on fact files whose
-- paths are repository-relative while the sources it is given are per-package
-- subtrees. A mapping that names nothing would otherwise be a report with
-- nothing under it and nobody the wiser.
sourcesForReport :: [SourceRoot] -> RunReport -> IO (SourceMap, Complaints)
sourcesForReport roots report = do
  found <- traverse readOne (reportFiles report)
  pure
    ( SourceMap (M.fromList (rights found)),
      complaintsOf (map ComplaintFailure (lefts found))
    )
  where
    readOne rp = do
      existing <- filterM doesFileExist (mapMaybe (`sourceFileIn` rp) roots)
      case existing of
        [] ->
          pure
            ( Left
                ( T.pack
                    ( unwords
                        [ "No source for",
                          T.unpack (relPathText rp) ++ ",",
                          "so it cannot be shown against its code.",
                          "Pass --source PREFIX=DIR for the package it is in."
                        ]
                    )
                )
            )
        (path : _) -> Right . (,) rp <$> readSource (toFilePath path)
