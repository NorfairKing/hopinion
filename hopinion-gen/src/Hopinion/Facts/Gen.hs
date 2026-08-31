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
import Hopinion.Facts
import Hopinion.Report (Complaint, Complaints, Failure, ParseFailure)
import Hopinion.Rule (Finding)
import Hopinion.Rule.Id
import Test.QuickCheck (elements)

-- | Built rather than filtered. An id is PascalCase and alphanumeric, which is
-- narrow enough that rejection sampling over arbitrary text finds one about
-- never: with the structural generator this spec took a minute and failed.
--
-- Shrinking truncates, which keeps the first character and so keeps the shape,
-- so every step of a shrink is still an id.
instance GenValid RuleId where
  genValid = do
    initial <- elements ['A' .. 'Z']
    rest <- genListOf (elements (['A' .. 'Z'] ++ ['a' .. 'z'] ++ ['0' .. '9'] ++ "_"))
    pure (RuleId (T.pack (initial : rest)))
  shrinkValid (RuleId t) = [RuleId (T.take n t) | n <- [1 .. T.length t - 1]]

instance GenValid Class

instance GenValid GuideRef

instance GenValid ModuleKey

instance GenValid PackageName

instance GenValid TypeHead

instance GenValid Position

instance GenValid Span

instance GenValid ComponentName

instance GenValid ComponentKind

instance GenValid ParseOutcome

instance GenValid Finding

instance GenValid ParseFailure

instance GenValid Failure

instance GenValid Complaint

instance GenValid Complaints
