{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a person reads: a report drawn against the code it points at.
--
-- Separate from the report itself because rendering needs the source and
-- judging does not. A command that reads a report file to decide whether it is
-- clean has no source to hand and must not need any; a command that shows one
-- to a person has to have it. 'SourceMap' is that dependency made explicit, so
-- a caller who cannot supply the source says so rather than silently rendering
-- reports with nothing under them.
module Hopinion.Report.Render
  ( SourceMap (..),
    emptySourceMap,
    reportFiles,
    renderReport,
    printReport,
    writeReportTo,
    sourcesForReport,
  )
where

import Control.Monad (filterM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LB
import Data.Either (lefts, rights)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Validity
import Data.Validity.Containers ()
import qualified Error.Diagnose as D
import GHC.Generics (Generic)
import Hopinion.Annotation (OverBroad (..), suppressionFor, suppressionIsFileScoped)
import Hopinion.Facts
import Hopinion.Project (SourceRoot, readSource, sourceFileIn)
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Path (toFilePath)
import Path.IO (doesFileExist)
import Prettyprinter (defaultLayoutOptions, layoutPretty, unAnnotate)
import Prettyprinter.Render.Text (renderStrict)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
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
  ComplaintUnused a -> Just (annotationFactSpan a)
  ComplaintOverBroad o -> Just (annotationFactSpan (overBroadAnnotation o))
  ComplaintProblem p -> Just (annotationProblemSpan p)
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
-- captured. Dropping the colour is not enough on its own: the styled renderer
-- still emits a reset sequence around every character, which is unreadable in
-- a log and would be the bulk of any golden of it.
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
    -- What the tool could not do, then what is wrong with the code, then what
    -- is wrong with the suppressions written about it. Findings among
    -- themselves are in source order, which is how a reader walks a file.
    ordering :: Complaint -> (Int, Maybe Span)
    ordering c = case c of
      ComplaintFailure _ -> (0, Nothing)
      ComplaintProblem _ -> (1, complaintSpan c)
      ComplaintFinding _ -> (2, complaintSpan c)
      ComplaintUnused _ -> (3, complaintSpan c)
      ComplaintOverBroad _ -> (4, complaintSpan c)

complaintReport :: RuleSet -> SourceMap -> Complaint -> D.Report String
complaintReport rs sources = \case
  ComplaintFailure t -> failureReport t
  ComplaintProblem p -> problemReport sources p
  ComplaintFinding f -> findingReport rs sources f
  ComplaintUnused a -> unusedReport sources a
  ComplaintOverBroad o -> overBroadReport sources o

-- | A caller must be able to tell "the code is bad" from "the tool could not
-- tell", so a failure carries no position: there is no code to point at.
failureReport :: Text -> D.Report String
failureReport t = D.Err (Just "HOPINION_FAILED") (T.unpack t) [] []

problemReport :: SourceMap -> AnnotationProblem -> D.Report String
problemReport sources p =
  D.Err
    (Just "BROKEN_SUPPRESSION")
    (T.unpack (annotationProblemMessage p))
    [(positionOf sources (annotationProblemSpan p), D.This "this suppression")]
    []

-- | The rule id is the code, because it is also what a reader has to type to
-- suppress the finding. The line from the standards goes under the marker, so
-- that the answer to "says who" is next to the code rather than in a document
-- nobody opens.
--
-- A finding whose rule this set does not have still says what it found and
-- where. That is a report from another rule set being drawn by this one, which
-- a report on disk makes possible; the message and the position belong to the
-- finding, and only what the standards say about it is missing.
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
              D.Note (T.unpack (ruleWhy rule)),
              D.Hint (suppressionHint sources f)
            ]

-- | Where to write the suppression, named as a place rather than gestured at.
--
-- A file-scoped suppression reaches the whole file and so needs no line. A
-- site-scoped one has to attach to the code it is about, and which of the two
-- this is is 'suppressionIsFileScoped', asked here rather than guessed so the
-- place named and the text offered cannot disagree.
--
-- The line named is not always the one the finding points at. A comment written
-- above another comment attaches to that comment rather than to the code under
-- it, so the line to name is the first one at or below the finding that is not
-- itself a comment.
--
-- Without the source there is no line to name, which is what a project run
-- from fact files alone has, so it says the same thing in the way that does
-- not need it.
suppressionHint :: SourceMap -> Finding -> String
suppressionHint (SourceMap srcs) f =
  unwords
    [ "To suppress, write this",
      place ++ ", and say why:",
      T.unpack (suppressionFor f "<reason>")
    ]
  where
    place :: String
    place
      | suppressionIsFileScoped f = "anywhere in the file"
      | otherwise = case M.lookup (spanFile (findingSpan f)) srcs of
          Nothing -> "on the line above the code it points at"
          Just src ->
            unwords
              [ "directly above line",
                show (suppressionLineIn src (findingSpan f)),
                "of",
                T.unpack (relPathText (spanFile (findingSpan f)))
              ]

-- | The line a site-scoped suppression has to be written above for it to attach
-- to the code the finding is about.
suppressionLineIn :: Text -> Span -> Int
suppressionLineIn src sp = go (positionLine (spanStart sp))
  where
    lineMap :: M.Map Int Text
    lineMap = M.fromList (zip [(1 :: Int) ..] (T.lines src))

    lastLine :: Int
    lastLine = maybe 0 fst (M.lookupMax lineMap)

    go :: Int -> Int
    go n
      | n > lastLine = positionLine (spanStart sp)
      | otherwise = case M.lookup n lineMap of
          Just line | isCommentOnly line -> go (n + 1)
          _ -> n

    isCommentOnly :: Text -> Bool
    isCommentOnly line =
      let s = T.strip line
       in T.isPrefixOf "--" s || T.isPrefixOf "{-" s

unusedReport :: SourceMap -> AnnotationFact -> D.Report String
unusedReport sources a =
  D.Err
    (Just "UNUSED_SUPPRESSION")
    (concat ["[allow:", T.unpack (ruleIdText (annotationFactRule a)), "] suppresses nothing."])
    [(positionOf sources (annotationFactSpan a), D.This "nothing here is reported")]
    [D.Hint "Remove it. A suppression that has outlived its reason is worse than no suppression."]

overBroadReport :: SourceMap -> OverBroad -> D.Report String
overBroadReport sources ob =
  let a = overBroadAnnotation ob
      n = overBroadCount ob
   in D.Err
        (Just "OVER_BROAD_SUPPRESSION")
        ( unwords
            [ concat ["[allow:", T.unpack (ruleIdText (annotationFactRule a)), "]"],
              "suppresses",
              show n,
              "findings at once."
            ]
        )
        [(positionOf sources (annotationFactSpan a), D.This "this suppression")]
        [D.Hint "Place it on the statement instead, or fix one of them."]

-- | GHC's end column is one past the last character, which is exactly what
-- diagnose underlines up to.
--
-- A span that starts and ends in the same place underlines nothing, and renders
-- as a marker with nothing under it. That is what a whole-file span is, and what
-- it means is the first line, so it is widened to cover that line. Doing it here
-- rather than where the span is made keeps the reported position honest: the
-- line length is a property of the source, which only the renderer has.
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
-- Encoded here rather than written through a text handle, because a report is
-- drawn with box-drawing characters and a Nix build runs under the C locale,
-- where writing one through the locale encoding fails outright.
writeReportTo :: RuleSet -> FilePath -> SourceMap -> RunReport -> IO ()
writeReportTo rs dir sources report = do
  createDirectoryIfMissing True dir
  LB.writeFile (dir </> reportDataFile) (encodeReport report)
  BS.writeFile (dir </> reportTextFile) (TE.encodeUtf8 (renderReport rs sources report))

-- | The source of every file the report points into, so that findings can be
-- shown against the code rather than only located, and a complaint for every
-- file the roots given do not account for.
--
-- One root per package, because the project layer runs on fact files whose
-- paths are repository-relative while the sources it is given are per-package
-- subtrees. Getting that mapping wrong used to mean a report with nothing under
-- it and nobody the wiser, which is the same silent degradation the fact-file
-- check exists to prevent, one flag over. So it is a complaint, and the report
-- carries it.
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
