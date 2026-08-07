{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The output contract.
--
-- Findings are printed in GHC's format so that editors and CI already know how
-- to parse them, and every finding prints the exact annotation to paste,
-- because whether the mechanism gets used at all depends on the annotation
-- being in front of the reader at the moment they decide to suppress.
module Hopinion.Report
  ( RunReport (..),
    emptyReport,
    renderReport,
    renderStats,
    exitCodeFor,
  )
where

import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Annotation (adoptionReasonText)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id
import System.Exit (ExitCode (..))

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

renderReport :: RunReport -> Text
renderReport report =
  T.unlines
    ( concat
        [ concatMap renderFailure (runReportFailures report),
          concatMap renderProblem (runReportProblems report),
          concatMap renderFinding (sortOn findingSpan (runReportFindings report)),
          concatMap renderUnused (runReportUnused report),
          concatMap renderOverBroad (runReportOverBroad report)
        ]
    )

renderFailure :: Text -> [Text]
renderFailure t = [T.concat ["hopinion: ", t]]

renderProblem :: AnnotationProblem -> [Text]
renderProblem p =
  [ T.concat [renderLoc (spanStart (annotationProblemSpan p)), ": suppression"],
    T.concat ["  ", annotationProblemMessage p]
  ]

renderFinding :: Finding -> [Text]
renderFinding f =
  [ T.concat [renderLoc (spanStart (findingSpan f)), ": ", ruleIdText (findingRule f)],
    T.concat ["  ", findingMessage f],
    "  To suppress, put this against the code it concerns and say why:",
    T.concat ["    -- [allow:", ruleIdText (findingRule f), "]"]
  ]

renderUnused :: AnnotationFact -> [Text]
renderUnused a =
  [ T.concat [renderLoc (spanStart (annotationFactSpan a)), ": unused suppression"],
    T.concat ["  [allow:", ruleIdText (annotationFactRule a), "] suppresses nothing. Remove it."]
  ]

renderOverBroad :: (AnnotationFact, Int) -> [Text]
renderOverBroad (a, n) =
  [ T.concat
      [ renderLoc (spanStart (annotationFactSpan a)),
        ": [allow:",
        ruleIdText (annotationFactRule a),
        "] suppresses ",
        T.pack (show n),
        " findings"
      ],
    "  Place it on the statement instead, or fix one of them."
  ]

renderLoc :: Loc -> Text
renderLoc l =
  T.concat
    [ relPathText (locFile l),
      ":",
      T.pack (show (locLine l)),
      ":",
      T.pack (show (locCol l))
    ]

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
