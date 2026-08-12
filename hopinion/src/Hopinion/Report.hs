{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The output contract: what a run has to say, how it crosses a process
-- boundary, and where it sits on disk.
--
-- Showing any of it to a person needs the code it is about, which the project
-- layer does not have, since it runs on fact files alone. That is why the
-- drawing of a report lives in "Hopinion.Report.Render" and this module knows
-- nothing about it: a command that only has to judge a report must not need a
-- source tree to do it.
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
    renderStats,
    encodeReport,
    decodeReport,
    factsFile,
    reportDataFile,
    reportTextFile,
    readReportFrom,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LB
import qualified Data.HashMap.Strict as HM
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Validity
import Data.Validity.Containers ()
import GHC.Generics (Generic)
import Hopinion.Annotation (OverBroad (..))
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id
import System.FilePath ((</>))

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

readReportFrom :: FilePath -> IO (Either Text (RunReport, Text))
readReportFrom dir = do
  contents <- LB.readFile (dir </> reportDataFile)
  case decodeReport contents of
    Left err -> pure (Left (T.pack (unwords [dir ++ ":", T.unpack err])))
    Right report -> do
      rendered <- TE.decodeUtf8 <$> BS.readFile (dir </> reportTextFile)
      pure (Right (report, rendered))
