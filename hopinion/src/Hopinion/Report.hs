{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a run has to say.
--
-- Showing any of it to a person needs the code it is about, so the drawing of a
-- report lives in "Hopinion.Report.Render" and this module knows nothing about
-- it: deciding whether a run is clean must not need a source tree.
module Hopinion.Report
  ( ParseFailure (..),
    Failure (..),
    renderFailure,
    Complaint (..),
    Complaints (..),
    complaintsOf,
    complaintsFindings,
    isClean,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Annotation (OverBroad (..))
import Hopinion.Facts
import Hopinion.Rule
import Path (File, Path, Rel)

-- | Where a module stopped being readable, and what the parser said about it.
-- The message is GHC's own, passed through rather than owned here.
data ParseFailure = ParseFailure
  { parseFailurePath :: !(Path Rel File),
    parseFailurePosition :: !Position,
    parseFailureMessage :: !Text
  }
  deriving stock (Show, Eq, Generic)

instance Validity ParseFailure

-- | What stopped the tool from being able to tell, as what happened rather than
-- as the sentence about it.
--
-- Typed, because a reader of a report is not always a person: a caller deciding
-- what a failure means should not have to match on prose. 'renderFailure' is the
-- only place any of these is put into words.
--
-- 'RepositoryUnreadable' carries a rendered sentence on purpose, where the other
-- two carry a repository-relative path: what could not be read about the
-- repository is said with absolute paths, and an absolute path in a report is a
-- store path nobody can navigate to.
data Failure
  = ModuleDidNotParse !ParseFailure
  | NoSourceFor !(Path Rel File)
  | RepositoryUnreadable !Text
  | ChoicesRefused !Text
  | RuleSetRefused !Text
  deriving stock (Show, Eq, Generic)

instance Validity Failure

-- | What one of those reads as, which is the only place any of them is put into
-- words.
renderFailure :: Failure -> Text
renderFailure = \case
  ModuleDidNotParse pf ->
    T.concat
      [ relPathText (parseFailurePath pf),
        ":",
        T.pack (show (positionLine (parseFailurePosition pf))),
        ":",
        T.pack (show (positionCol (parseFailurePosition pf))),
        ": ",
        parseFailureMessage pf
      ]
  NoSourceFor rp -> T.concat ["There is nothing to read at ", relPathText rp, "."]
  RepositoryUnreadable t -> t
  ChoicesRefused t -> t
  RuleSetRefused t -> t

-- | One thing a run has to complain about.
--
-- Two kinds and one list, because both of them fail the run and only the
-- rendering treats them differently. Two lists would be two appends in the
-- 'Semigroup', two empties in the 'Monoid', two fields in the codec and two ways
-- to add a kind and forget one of them.
--
-- A reader must still be able to tell "the code is wrong" from "the tool could
-- not tell", which is what 'ComplaintFailure' is: it carries no position,
-- because there is no code to point at.
data Complaint
  = ComplaintFinding !Finding
  | ComplaintUnused !AnnotationFact
  | ComplaintOverBroad !OverBroad
  | ComplaintProblem !AnnotationProblem
  | ComplaintFailure !Failure
  deriving stock (Show, Eq, Generic)

instance Validity Complaint

-- | Everything a run has to say, which is everything it has to complain about.
-- A clean run is 'mempty', which is the whole of what 'isClean' has to ask.
newtype Complaints = Complaints {complaintList :: [Complaint]}
  deriving stock (Show, Eq, Generic)
  deriving newtype (Semigroup, Monoid)

instance Validity Complaints

complaintsOf :: [Complaint] -> Complaints
complaintsOf = Complaints

-- | The findings alone, which is what a test asking what a rule found asks.
complaintsFindings :: Complaints -> [Finding]
complaintsFindings cs = [f | ComplaintFinding f <- complaintList cs]

-- | The only question a caller deciding whether to fail has to ask. A run with
-- nothing to complain about is one whose complaints are 'mempty', so this
-- cannot go stale when a kind of complaint is added.
isClean :: Complaints -> Bool
isClean = (== mempty)
