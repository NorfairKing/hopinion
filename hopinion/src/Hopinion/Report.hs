{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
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
    isClean,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.HashMap.Strict as HM
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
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
  deriving (FromJSON, ToJSON) via (Autodocodec ParseFailure)

instance Validity ParseFailure

instance HasCodec ParseFailure where
  codec =
    object "ParseFailure" $
      ParseFailure
        <$> requiredFieldWith "path" relPathCodec "the module that did not parse" .= parseFailurePath
        <*> requiredField "position" "where it stopped" .= parseFailurePosition
        <*> requiredField "message" "what the parser said" .= parseFailureMessage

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
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Failure)

instance Validity Failure

instance HasCodec Failure where
  codec =
    named "Failure" $
      object "Failure" $
        discriminatedUnionCodec "kind" enc dec
    where
      enc = \case
        ModuleDidNotParse pf -> ("did-not-parse", mapToEncoder pf (requiredField' "did-not-parse"))
        NoSourceFor rp -> ("no-source", mapToEncoder rp (requiredFieldWith' "no-source" relPathCodec))
        RepositoryUnreadable t -> ("unreadable", mapToEncoder t (requiredField' "unreadable"))
      dec =
        HM.fromList
          [ ("did-not-parse", ("a module the tool could not read", mapToDecoder ModuleDidNotParse (requiredField' "did-not-parse"))),
            ("no-source", ("a reported path no source root accounts for", mapToDecoder NoSourceFor (requiredFieldWith' "no-source" relPathCodec))),
            ("unreadable", ("what stopped the repository from being read", mapToDecoder RepositoryUnreadable (requiredField' "unreadable")))
          ]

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
  | ComplaintFailure !Failure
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

-- | Everything a run has to say, which is everything it has to complain about.
-- A clean run is 'mempty', which is the whole of what 'isClean' has to ask.
newtype Complaints = Complaints {complaintList :: [Complaint]}
  deriving stock (Show, Eq, Generic)
  deriving newtype (Semigroup, Monoid)
  deriving (FromJSON, ToJSON) via (Autodocodec Complaints)

instance Validity Complaints

instance HasCodec Complaints where
  codec = named "Complaints" (dimapCodec Complaints complaintList codec)

complaintsOf :: [Complaint] -> Complaints
complaintsOf = Complaints

-- | The only question a caller deciding whether to fail has to ask. A run with
-- nothing to complain about is one whose complaints are 'mempty', so this
-- cannot go stale when a kind of complaint is added.
isClean :: Complaints -> Bool
isClean = (== mempty)
