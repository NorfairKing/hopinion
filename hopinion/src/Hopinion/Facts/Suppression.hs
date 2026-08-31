{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a suppression is, once it has been read out of a comment.
--
-- Separate from the rest of the facts because these are the only ones nothing
-- in a repository produces: every other fact is something a module contains,
-- and these are what somebody wrote about a finding.
--
-- 'NonEmptyText' lives here rather than beside the other small types because
-- the mandatory reason is the only thing that wants it, and keeping the two in
-- one module is what keeps its constructor private. That privacy is the type:
-- 'nonEmptyText' is the only way to make one, so the empty reason is
-- unrepresentable rather than rejected at run time.
module Hopinion.Facts.Suppression
  ( NonEmptyText,
    nonEmptyText,
    nonEmptyTextText,
    AnnotationPrecision (..),
    Reason (..),
    adoptionReason,
    adoptionReasonText,
    AnnotationFact (..),
    AnnotationProblem (..),
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Facts.Place
import Hopinion.Rule.Id

-- | A suppression with no reason is a config exception with extra steps, so the
-- mandatory reason is unrepresentable to violate rather than checked at runtime.
--
-- Abstract on purpose: 'nonEmptyText' is the only way to make one, so a caller
-- cannot write the empty one by hand.
newtype NonEmptyText = NonEmptyText Text
  deriving stock (Show, Eq, Ord, Generic)

instance Validity NonEmptyText where
  validate net@(NonEmptyText t) =
    mconcat
      [ genericValidate net,
        declare "the text is not empty" (not (T.null t))
      ]

nonEmptyText :: Text -> Maybe NonEmptyText
nonEmptyText t = if T.null t then Nothing else Just (NonEmptyText t)

nonEmptyTextText :: NonEmptyText -> Text
nonEmptyTextText (NonEmptyText t) = t

data AnnotationPrecision
  = PrecisionFile
  | PrecisionDecl
  | PrecisionStatement !Span
  deriving stock (Show, Eq, Generic)

instance Validity AnnotationPrecision

-- | Two constructors rather than a magic string, so the adoption-debt
-- meta-check is a pattern match.
data Reason
  = ReasonAdoption
  | ReasonGiven !NonEmptyText
  deriving stock (Show, Eq, Generic)

instance Validity Reason

-- | Fixed, so the adoption-debt meta-check is a pattern match rather than a
-- string comparison scattered around.
adoptionReason :: NonEmptyText
adoptionReason = NonEmptyText "pre-existing at adoption"

adoptionReasonText :: Text
adoptionReasonText = nonEmptyTextText adoptionReason

data AnnotationFact = AnnotationFact
  { annotationFactRule :: !RuleId,
    annotationFactScope :: !ScopeKey,
    annotationFactPrecision :: !AnnotationPrecision,
    annotationFactReason :: !Reason,
    annotationFactSpan :: !Span
  }
  deriving stock (Show, Eq, Generic)

instance Validity AnnotationFact

-- | A comment that meant to be a suppression and is not one. Carried as a fact
-- rather than thrown at extraction time, because a suppression that silently
-- suppresses nothing is the failure this whole mechanism exists to prevent.
data AnnotationProblem = AnnotationProblem
  { annotationProblemSpan :: !Span,
    annotationProblemMessage :: !Text
  }
  deriving stock (Show, Eq, Generic)

instance Validity AnnotationProblem
