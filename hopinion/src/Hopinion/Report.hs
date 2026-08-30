{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The output contract: what a run has to say, how it crosses a process
-- boundary, and where it sits on disk.
--
-- Showing any of it to a person needs the code it is about, which the project
-- layer does not have. So the drawing of a report lives in
-- "Hopinion.Report.Render" and this module knows nothing about it: a command
-- that only has to judge a report must not need a source tree.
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
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.ByteString.Lazy as LB
import qualified Data.HashMap.Strict as HM
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Containers ()
import GHC.Generics (Generic)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id

-- | One thing a run has to complain about.
--
-- Five kinds and one list, because every one of them fails the run and only the
-- rendering treats them differently. Five lists would be five appends in the
-- Semigroup, five empties in the Monoid, five fields in the codec and five ways
-- to add a kind and forget one of them.
--
-- A reader must still be able to tell "the code is wrong" from "the tool could
-- not tell", which is what 'ComplaintFailure' is: it carries no position,
-- because there is no code to point at.
data Complaint
  = ComplaintFinding !Finding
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
        ComplaintFailure t -> ("failure", mapToEncoder t (requiredField' "failure"))
      dec =
        HM.fromList
          [ ("finding", ("code a rule reported on", mapToDecoder ComplaintFinding (requiredField' "finding"))),
            ("failure", ("what stopped the tool from being able to tell", mapToDecoder ComplaintFailure (requiredField' "failure")))
          ]

-- | Everything a run has to complain about. A clean run is 'mempty', which is
-- the whole of what 'isClean' has to ask.
--
-- Separate from 'RunStats' so that a wrapper deciding whether to fail reads
-- only this and cannot read a count by mistake.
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
    -- | How many modules a build answered for, counted by the project layer
    -- because it is the layer that sees every module.
    --
    -- A rule that asks the compiler what a module generates gets a different
    -- answer with a build than without, and both look the same in a finding
    -- count. Zero here says the run had no build behind it.
    -- | Every suppression the level that produced this report judged, which is
    -- what makes the adoption debt a number that can only be paid down.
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
        runStatsRulesRun = S.union (runStatsRulesRun a) (runStatsRulesRun b)
      }

instance Monoid RunStats where
  mempty =
    RunStats
      { runStatsUnread = [],
        runStatsRulesRun = S.empty
      }

instance HasCodec RunStats where
  codec =
    object "RunStats" $
      RunStats
        <$> optionalFieldWithOmittedDefault "unread" [] "modules with no Haskell to read" .= runStatsUnread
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

-- | A report whose only content is that the tool could not tell. Plural because
-- each reason is a fix, and hearing them one run at a time is one build apiece.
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
                  [ "modules not read: ",
                    T.pack (show (length (runStatsUnread stats))),
                    ", whose source is a preprocessor's input rather than Haskell"
                  ]
              | not (null (runStatsUnread stats))
              ]
            ]
        )
  where
    count r xs f = length [x | x <- xs, f x == r]
