{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Generators for the fact types, in the gen package so they are not compiled
-- into the executable.
module Hopinion.Facts.Gen () where

import Data.GenValidity
import Data.GenValidity.Aeson ()
import Data.GenValidity.Containers ()
import Data.GenValidity.Path ()
import Data.GenValidity.Text ()
import qualified Data.Text as T
import Hopinion.Annotation (OverBroad)
import Hopinion.Check.Package.GenValidInGenPackage (Generators)
import Hopinion.Check.Project.GenValidSpecPerGenValid (Obligations)
import Hopinion.Comment (RawComment)
import Hopinion.Facts
import Hopinion.Report (Complaints, RunReport, RunStats)
import Hopinion.Rule (Abstention, AbstentionReason, Finding)
import Hopinion.Rule.Id

instance GenValid RawComment

instance GenValid RuleId

instance GenValid Level

instance GenValid Class

instance GenValid GuideRef

instance GenValid RelPath

instance GenValid ModuleKey

instance GenValid DeclName

instance GenValid PackageName

instance GenValid TypeHead

instance GenValid NonEmptyText where
  genValid = do
    c <- genValid
    t <- genValid
    case nonEmptyText (T.cons c t) of
      Just net -> pure net
      -- Unreachable: a text with a character consed on is never empty. Written
      -- as a retry rather than an error so the generator stays total.
      Nothing -> genValid
  shrinkValid _ = []

instance GenValid Position

instance GenValid Span

instance GenValid ScopeKey

instance GenValid ComponentKind

instance GenValid ParseOutcome

instance GenValid DeclKind

instance GenValid DeclFact

instance GenValid InstanceOrigin

instance GenValid InstanceFact

instance GenValid CommentStyle

instance GenValid Attachment

instance GenValid CommentFact

instance GenValid AnnotationPrecision

instance GenValid Reason

instance GenValid AnnotationFact

instance GenValid AnnotationProblem

instance GenValid TypeAppFact

instance GenValid TemplateHaskellUse

instance GenValid ModuleFacts

instance GenValid Generators

instance GenValid Obligations

instance GenValid PackageRole

instance GenValid FormatVersion

instance GenValid ToolVersion

instance GenValid PackageFacts

instance GenValid GenPackage

instance GenValid PackagePair

instance GenValid Finding

instance GenValid AbstentionReason

instance GenValid Abstention

instance GenValid OverBroad

instance GenValid Complaints

instance GenValid RunStats

instance GenValid RunReport
