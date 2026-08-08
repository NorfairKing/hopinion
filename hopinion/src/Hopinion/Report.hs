{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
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
    emptyReport,
    SourceMap (..),
    emptySourceMap,
    reportFiles,
    renderReport,
    printReport,
    renderStats,
    exitCodeFor,
  )
where

import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Validity
import qualified Error.Diagnose as D
import GHC.Generics (Generic)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (ruleFor)
import Prettyprinter (defaultLayoutOptions, layoutPretty, unAnnotate)
import Prettyprinter.Render.Text (renderStrict)
import System.Exit (ExitCode (..))
import System.IO (Handle, hIsTerminalDevice)

data RunReport = RunReport
  { runReportFindings :: ![Finding],
    runReportAbstentions :: ![Abstention],
    -- | Every suppression the level that produced this report judged, which is
    -- what makes the adoption debt a number that can only be paid down.
    runReportAnnotations :: ![AnnotationFact],
    runReportUnused :: ![AnnotationFact],
    runReportOverBroad :: ![(AnnotationFact, Int)],
    runReportProblems :: ![AnnotationProblem],
    -- | What stopped the tool from being able to tell, as opposed to what is
    -- wrong with the code. A caller must be able to tell those apart.
    runReportFailures :: ![Text],
    runReportRulesRun :: ![RuleId]
  }
  deriving stock (Show, Eq, Generic)

instance Validity RunReport

instance Semigroup RunReport where
  a <> b =
    RunReport
      { runReportFindings = runReportFindings a ++ runReportFindings b,
        runReportAbstentions = runReportAbstentions a ++ runReportAbstentions b,
        runReportAnnotations = runReportAnnotations a ++ runReportAnnotations b,
        runReportUnused = runReportUnused a ++ runReportUnused b,
        runReportOverBroad = runReportOverBroad a ++ runReportOverBroad b,
        runReportProblems = runReportProblems a ++ runReportProblems b,
        runReportFailures = runReportFailures a ++ runReportFailures b,
        runReportRulesRun = runReportRulesRun a ++ runReportRulesRun b
      }

instance Monoid RunReport where
  mempty = emptyReport

emptyReport :: RunReport
emptyReport =
  RunReport
    { runReportFindings = [],
      runReportAbstentions = [],
      runReportAnnotations = [],
      runReportUnused = [],
      runReportOverBroad = [],
      runReportProblems = [],
      runReportFailures = [],
      runReportRulesRun = []
    }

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
  nub
    ( map
        spanFile
        ( concat
            [ map findingSpan (runReportFindings report),
              map annotationFactSpan (runReportUnused report),
              map (annotationFactSpan . fst) (runReportOverBroad report),
              map annotationProblemSpan (runReportProblems report)
            ]
        )
    )

-- | Deterministic and free of escape sequences, which is both what a test can
-- assert on and what belongs in a build log.
renderReport :: SourceMap -> RunReport -> Text
renderReport sources report =
  if null (reportsIn report) then "" else rendered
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
  | null (reportsIn report) = pure ()
  | otherwise = do
      isTerminal <- hIsTerminalDevice handle
      if isTerminal
        then D.printDiagnostic handle D.WithUnicode (D.TabSize 2) D.defaultStyle (diagnosticFor sources report)
        else TIO.hPutStr handle (renderReport sources report)

diagnosticFor :: SourceMap -> RunReport -> D.Diagnostic String
diagnosticFor (SourceMap sources) report =
  foldl' D.addReport withFiles (reportsIn report)
  where
    withFiles =
      foldl'
        (\d (rp, contents) -> D.addFile d (T.unpack (relPathText rp)) (T.unpack contents))
        mempty
        (M.toList sources)

-- | Everything the run has to say, in the order a reader wants it: what the
-- tool could not do, then what is wrong with the code, then what is wrong with
-- the suppressions written about it.
reportsIn :: RunReport -> [D.Report String]
reportsIn report =
  concat
    [ map failureReport (runReportFailures report),
      map problemReport (runReportProblems report),
      map findingReport (sortOn findingSpan (runReportFindings report)),
      map unusedReport (runReportUnused report),
      map overBroadReport (runReportOverBroad report)
    ]

-- | A caller must be able to tell "the code is bad" from "the tool could not
-- tell", so a failure carries no position: there is no code to point at.
failureReport :: Text -> D.Report String
failureReport t = D.Err (Just "HOPINION_FAILED") (T.unpack t) [] []

problemReport :: AnnotationProblem -> D.Report String
problemReport p =
  D.Err
    (Just "BROKEN_SUPPRESSION")
    (T.unpack (annotationProblemMessage p))
    [(positionOf (annotationProblemSpan p), D.This "this suppression")]
    []

-- | The rule id is the code, because it is also what a reader has to type to
-- suppress the finding. The line from the standards goes under the marker, so
-- that the answer to "says who" is next to the code rather than in a document
-- nobody opens.
findingReport :: Finding -> D.Report String
findingReport f =
  let rule = ruleFor (findingRule f)
      rid = T.unpack (ruleIdText (findingRule f))
   in D.Err
        (Just rid)
        (T.unpack (findingMessage f))
        [(positionOf (findingSpan f), D.This (T.unpack (guideRefSection (ruleGuide rule))))]
        [ D.Note (unwords ["From", T.unpack (guideRefFile (ruleGuide rule)) ++ ".", T.unpack (ruleText rule)]),
          D.Hint
            ( unwords
                [ "To suppress, put this against the code it concerns and say why:",
                  concat ["-- [allow:", rid, "] <reason>"]
                ]
            )
        ]

unusedReport :: AnnotationFact -> D.Report String
unusedReport a =
  D.Err
    (Just "UNUSED_SUPPRESSION")
    (concat ["[allow:", T.unpack (ruleIdText (annotationFactRule a)), "] suppresses nothing."])
    [(positionOf (annotationFactSpan a), D.This "nothing here is reported")]
    [D.Hint "Remove it. A suppression that has outlived its reason is worse than no suppression."]

overBroadReport :: (AnnotationFact, Int) -> D.Report String
overBroadReport (a, n) =
  D.Err
    (Just "OVER_BROAD_SUPPRESSION")
    ( unwords
        [ concat ["[allow:", T.unpack (ruleIdText (annotationFactRule a)), "]"],
          "suppresses",
          show n,
          "findings at once."
        ]
    )
    [(positionOf (annotationFactSpan a), D.This "this suppression")]
    [D.Hint "Place it on the statement instead, or fix one of them."]

-- | GHC's end column is one past the last character, which is exactly what
-- diagnose underlines up to.
positionOf :: Span -> D.Position
positionOf sp =
  D.Position
    { D.begin = (positionLine (spanStart sp), positionCol (spanStart sp)),
      D.end = (positionLine (spanEnd sp), positionCol (spanEnd sp)),
      D.file = T.unpack (relPathText (spanFile sp))
    }

-- | Abstention counts are the measurement that says whether a rule needs more
-- machinery, so they are output rather than a log line. A rule abstaining zero
-- times where it should abstain looks exactly like compliance.
renderStats :: RunReport -> Text
renderStats report =
  let rulesRun = nub (runReportRulesRun report)
   in T.unlines
        ( concat
            [ [T.concat ["rules run: ", T.pack (show (length rulesRun))]],
              [ T.concat
                  [ ruleIdText r,
                    ": ",
                    T.pack (show (count r (runReportFindings report) findingRule)),
                    " findings, ",
                    T.pack (show (count r (runReportAbstentions report) abstentionRule)),
                    " abstentions"
                  ]
              | r <- rulesRun
              ],
              [ T.concat ["  abstained ", abstentionReasonText reason, ": ", T.pack (show n)]
              | (reason, n) <- M.toList (abstentionsByReason report)
              ],
              [ T.concat
                  [ "adoption debt: ",
                    T.pack (show (length [a | a <- runReportAnnotations report, annotationFactReason a == ReasonAdoption])),
                    " suppressions with the reason ",
                    adoptionReasonText
                  ]
              ]
            ]
        )
  where
    count r xs f = length [x | x <- xs, f x == r]

abstentionsByReason :: RunReport -> M.Map AbstentionReason Int
abstentionsByReason report =
  M.fromListWith (+) [(abstentionReason a, 1 :: Int) | a <- runReportAbstentions report]

-- | A caller must be able to tell "the code is bad" from "the tool could not
-- tell", because those want different responses in CI.
exitCodeFor :: RunReport -> ExitCode
exitCodeFor report
  | not (null (runReportFailures report)) || not (null (runReportProblems report)) = ExitFailure 3
  | not (null (runReportFindings report)) = ExitFailure 1
  | not (null (runReportUnused report)) = ExitFailure 2
  | otherwise = ExitSuccess
