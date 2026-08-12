{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The output contract.
--
-- Every finding is shown against the code it is about, with the line from the
-- standards it comes from under the marker and the exact annotation to paste
-- underneath, because whether the suppression mechanism gets used at all
-- depends on the annotation being in front of the reader at the moment they
-- decide to suppress.
--
-- Showing the code means having the code, which the project layer does not: it
-- runs on fact files alone. 'SourceMap' is that dependency made explicit, so a
-- caller that cannot supply the source says so rather than silently rendering
-- reports with nothing under them.
module Hopinion.Report
  ( RunReport (..),
    Complaint (..),
    Complaints (..),
    complaintsOf,
    complaintsFindings,
    complaintsFailures,
    RunStats (..),
    emptyReport,
    complaintsReport,
    failedReport,
    statsReport,
    isClean,
    SourceMap (..),
    emptySourceMap,
    reportFiles,
    renderReport,
    printReport,
    renderStats,
    encodeReport,
    decodeReport,
    factsFile,
    writeReportTo,
    readReportFrom,
    sourcesForReport,
  )
where

import Autodocodec
import Control.Monad (filterM)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LB
import Data.Either (lefts, rights)
import qualified Data.HashMap.Strict as HM
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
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
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (ruleFor)
import Path (toFilePath)
import Path.IO (doesFileExist)
import Prettyprinter (defaultLayoutOptions, layoutPretty, unAnnotate)
import Prettyprinter.Render.Text (renderStrict)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (Handle, hIsTerminalDevice)

-- | One thing a run has to complain about.
--
-- Five kinds and one list, because every one of them fails the run and the only
-- code that treats them differently is the rendering, which cases over them
-- anyway. As five lists this was five appends in the Semigroup, five empties in
-- the Monoid, five fields in the codec and five ways to add a kind and forget
-- one of them.
--
-- A reader must still be able to tell "the code is wrong" from "the tool could
-- not tell", which is what 'ComplaintFailure' is: it carries no position,
-- because there is no code to point at.
data Complaint
  = ComplaintFinding !Finding
  | ComplaintUnused !AnnotationFact
  | ComplaintOverBroad !OverBroad
  | ComplaintProblem !AnnotationProblem
  | ComplaintFailure !Text
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Complaint)

instance Validity Complaint

instance HasCodec Complaint where
  codec =
    named "Complaint" $
      object "Complaint" $
        discriminatedUnionCodec "kind" enc dec
    where
      enc = \case
        ComplaintFinding f -> ("finding", mapToEncoder f (requiredField' "finding"))
        ComplaintUnused a -> ("unused", mapToEncoder a (requiredField' "unused"))
        ComplaintOverBroad o -> ("over-broad", mapToEncoder o (requiredField' "over-broad"))
        ComplaintProblem p -> ("problem", mapToEncoder p (requiredField' "problem"))
        ComplaintFailure t -> ("failure", mapToEncoder t (requiredField' "failure"))
      dec =
        HM.fromList
          [ ("finding", ("code a rule reported on", mapToDecoder ComplaintFinding (requiredField' "finding"))),
            ("unused", ("a suppression that answers for nothing", mapToDecoder ComplaintUnused (requiredField' "unused"))),
            ("over-broad", ("a suppression answering for more than one finding", mapToDecoder ComplaintOverBroad (requiredField' "over-broad"))),
            ("problem", ("a comment that meant to be a suppression", mapToDecoder ComplaintProblem (requiredField' "problem"))),
            ("failure", ("what stopped the tool from being able to tell", mapToDecoder ComplaintFailure (requiredField' "failure")))
          ]

-- | Everything a run has to complain about. A clean run is 'mempty', which is
-- the whole of what 'isClean' has to ask.
--
-- Separate from 'RunStats' because the two answer different questions and a
-- caller almost always wants one of them: a wrapper deciding whether to fail
-- reads only this, and reading a count by mistake cannot happen.
newtype Complaints = Complaints {complaintList :: [Complaint]}
  deriving stock (Show, Eq, Generic)
  deriving newtype (Semigroup, Monoid)
  deriving (FromJSON, ToJSON) via (Autodocodec Complaints)

instance Validity Complaints

instance HasCodec Complaints where
  codec = named "Complaints" (dimapCodec Complaints complaintList codec)

-- | The findings alone, which is what adoption and the finding count want.
complaintsFindings :: Complaints -> [Finding]
complaintsFindings cs = [f | ComplaintFinding f <- complaintList cs]

-- | The failures alone, which is what a caller asking "could the tool tell at
-- all" wants, and what a test asserting the answer to that asks.
complaintsFailures :: Complaints -> [Text]
complaintsFailures cs = [t | ComplaintFailure t <- complaintList cs]

complaintsOf :: [Complaint] -> Complaints
complaintsOf = Complaints

-- | What the run counted, which is as true of a clean run as of a dirty one.
data RunStats = RunStats
  { -- | Every module the Haskell rules could not be run over, because its
    -- source is a preprocessor's input and holds no Haskell. Counted rather
    -- than left out, because a module nothing ran over and a module nothing
    -- found anything in produce the same number of findings.
    runStatsUnread :: ![RelPath],
    -- | How many modules a build answered for, which the project layer counts
    -- because it is the layer that sees every module.
    --
    -- This is what makes a quiet run legible. A rule that asks the compiler what
    -- a module generates gets a different answer with a build than without, and
    -- both answers look the same in a finding count. Zero here says the run had
    -- no build behind it, which is a fact about the run rather than about the
    -- code.
    runStatsCompiled :: !Int,
    -- | Every suppression the level that produced this report judged, which is
    -- what makes the adoption debt a number that can only be paid down.
    runStatsAnnotations :: ![AnnotationFact],
    -- | A set rather than a list: the layers below produce this once per module
    -- per rule, and only the distinct rules were ever wanted.
    runStatsRulesRun :: !(Set RuleId)
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RunStats)

instance Validity RunStats

instance Semigroup RunStats where
  a <> b =
    RunStats
      { runStatsUnread = runStatsUnread a ++ runStatsUnread b,
        runStatsCompiled = runStatsCompiled a + runStatsCompiled b,
        runStatsAnnotations = runStatsAnnotations a ++ runStatsAnnotations b,
        runStatsRulesRun = S.union (runStatsRulesRun a) (runStatsRulesRun b)
      }

instance Monoid RunStats where
  mempty =
    RunStats
      { runStatsUnread = [],
        runStatsCompiled = 0,
        runStatsAnnotations = [],
        runStatsRulesRun = S.empty
      }

instance HasCodec RunStats where
  codec =
    object "RunStats" $
      RunStats
        <$> optionalFieldWithOmittedDefault "unread" [] "modules with no Haskell to read" .= runStatsUnread
        <*> optionalFieldWithOmittedDefault "compiled" 0 "modules a build answered for" .= runStatsCompiled
        <*> optionalFieldWithOmittedDefault "annotations" [] "every suppression this level judged" .= runStatsAnnotations
        <*> optionalFieldWithOmittedDefault "rules-run" S.empty "which rules ran" .= runStatsRulesRun

data RunReport = RunReport
  { runReportComplaints :: !Complaints,
    runReportStats :: !RunStats
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RunReport)

instance Validity RunReport

instance Semigroup RunReport where
  a <> b =
    RunReport
      { runReportComplaints = runReportComplaints a <> runReportComplaints b,
        runReportStats = runReportStats a <> runReportStats b
      }

instance Monoid RunReport where
  mempty = emptyReport

instance HasCodec RunReport where
  codec =
    object "RunReport" $
      RunReport
        <$> requiredField "complaints" "what the run has to complain about" .= runReportComplaints
        <*> requiredField "stats" "what the run counted" .= runReportStats

emptyReport :: RunReport
emptyReport = RunReport {runReportComplaints = mempty, runReportStats = mempty}

complaintsReport :: Complaints -> RunReport
complaintsReport c = emptyReport {runReportComplaints = c}

statsReport :: RunStats -> RunReport
statsReport s = emptyReport {runReportStats = s}

-- | The only question a caller deciding whether to fail has to ask. A run with
-- nothing to complain about is one whose complaints are 'mempty', so this
-- cannot go stale when a kind of complaint is added.
isClean :: RunReport -> Bool
isClean report = runReportComplaints report == mempty

-- | A report that is nothing but the tool saying it could not do its job.
-- | A report whose only content is that the tool could not tell, for as many
-- reasons as it has. Plural because a caller that can name several is a caller
-- whose reader should see several: each one is a fix, and hearing them one run
-- at a time is one build apiece.
failedReport :: [Text] -> RunReport
failedReport ts = complaintsReport (complaintsOf (map ComplaintFailure ts))

-- | Reports cross a process boundary the same way facts do, and for the same
-- reason: the layer that produces one is not the layer that decides what it
-- means.
encodeReport :: RunReport -> LB.ByteString
encodeReport = JSON.encode . toJSONViaCodec

decodeReport :: LB.ByteString -> Either Text RunReport
decodeReport bs = case JSON.eitherDecode bs of
  Left err -> Left (T.pack err)
  Right value -> case JSON.parseEither parseJSONViaCodec value of
    Left err -> Left (T.pack err)
    Right report -> Right report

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
renderReport :: SourceMap -> RunReport -> Text
renderReport sources report =
  if isClean report then "" else rendered
  where
    rendered =
      T.snoc
        ( renderStrict
            ( layoutPretty
                defaultLayoutOptions
                (unAnnotate (D.prettyDiagnostic D.WithUnicode (D.TabSize 2) (diagnosticFor sources report)))
            )
        )
        '\n'

-- | Coloured when a person is looking, plain when the output is being
-- captured. Dropping the colour is not enough on its own: the styled renderer
-- still emits a reset sequence around every character, which is unreadable in
-- a log and would be the bulk of any golden of it.
printReport :: Handle -> SourceMap -> RunReport -> IO ()
printReport handle sources report
  | isClean report = pure ()
  | otherwise = do
      isTerminal <- hIsTerminalDevice handle
      if isTerminal
        then D.printDiagnostic handle D.WithUnicode (D.TabSize 2) D.defaultStyle (diagnosticFor sources report)
        else TIO.hPutStr handle (renderReport sources report)

diagnosticFor :: SourceMap -> RunReport -> D.Diagnostic String
diagnosticFor sm@(SourceMap sources) report =
  foldl' D.addReport withFiles (reportsIn sm report)
  where
    withFiles =
      foldl'
        (\d (rp, contents) -> D.addFile d (T.unpack (relPathText rp)) (T.unpack contents))
        mempty
        (M.toList sources)

-- | Everything the run has to say, in the order a reader wants it: what the
-- tool could not do, then what is wrong with the code, then what is wrong with
-- the suppressions written about it.
reportsIn :: SourceMap -> RunReport -> [D.Report String]
reportsIn sources report = map (complaintReport sources) (sortOn ordering (complaintList (runReportComplaints report)))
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

complaintReport :: SourceMap -> Complaint -> D.Report String
complaintReport sources = \case
  ComplaintFailure t -> failureReport t
  ComplaintProblem p -> problemReport sources p
  ComplaintFinding f -> findingReport sources f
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
findingReport :: SourceMap -> Finding -> D.Report String
findingReport sources f =
  let rule = ruleFor (findingRule f)
      rid = T.unpack (ruleIdText (findingRule f))
   in D.Err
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

-- | What the run counted, which is what tells a quiet rule from a rule that
-- never ran: a module nothing could read produces the same number of findings
-- as a module with nothing wrong in it, and only this says which happened.
renderStats :: RunReport -> Text
renderStats report =
  let stats = runReportStats report
      complaints = runReportComplaints report
   in T.unlines
        ( concat
            [ [T.concat ["rules run: ", T.pack (show (S.size (runStatsRulesRun stats)))]],
              [ T.concat
                  [ ruleIdText r,
                    ": ",
                    T.pack (show (count r (complaintsFindings complaints) findingRule)),
                    " findings"
                  ]
              | r <- S.toList (runStatsRulesRun stats)
              ],
              [ T.concat
                  [ "modules the compiler answered for: ",
                    T.pack (show (runStatsCompiled stats))
                  ]
              ],
              [ T.concat
                  [ "modules not read: ",
                    T.pack (show (length (runStatsUnread stats))),
                    ", whose source is a preprocessor's input rather than Haskell"
                  ]
              | not (null (runStatsUnread stats))
              ],
              [ T.concat
                  [ "adoption debt: ",
                    T.pack (show (length [a | a <- runStatsAnnotations stats, annotationFactReason a == ReasonAdoption])),
                    " suppressions with the reason ",
                    adoptionReasonText
                  ]
              ]
            ]
        )
  where
    count r xs f = length [x | x <- xs, f x == r]

-- | What a package's output directory holds: the facts for a later command to
-- read, the report as data for a later command to judge, and the report as text
-- for a person to read. Named together because a directory with some of them is
-- a directory the next command cannot use.
factsFile :: FilePath
factsFile = "facts.db"

reportDataFile :: FilePath
reportDataFile = "report.json"

reportTextFile :: FilePath
reportTextFile = "report.txt"

-- | A report as an artifact: the data, and the rendering.
--
-- The rendering is written by whoever has the source rather than by whatever
-- judges the report later, because rendering needs the source.
--
-- Encoded here rather than written through a text handle, because a report is
-- drawn with box-drawing characters and a Nix build runs under the C locale,
-- where writing one through the locale encoding fails outright.
writeReportTo :: FilePath -> SourceMap -> RunReport -> IO ()
writeReportTo dir sources report = do
  createDirectoryIfMissing True dir
  LB.writeFile (dir </> reportDataFile) (encodeReport report)
  BS.writeFile (dir </> reportTextFile) (TE.encodeUtf8 (renderReport sources report))

readReportFrom :: FilePath -> IO (Either Text (RunReport, Text))
readReportFrom dir = do
  contents <- LB.readFile (dir </> reportDataFile)
  case decodeReport contents of
    Left err -> pure (Left (T.pack (unwords [dir ++ ":", T.unpack err])))
    Right report -> do
      rendered <- TE.decodeUtf8 <$> BS.readFile (dir </> reportTextFile)
      pure (Right (report, rendered))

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
