{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Hopinion.Check.Hs.FileExistenceToctou.Fact
  ( GuardShape (..),
    ExistenceGuard (..),
  )
where

import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Facts.Place

-- | How the existence check reaches the branch it decides.
--
-- Two rather than one because the finding points at different code in each:
-- a bound result is found at its binding, and a monadic conditional is found
-- where it is applied.
data GuardShape
  = GuardShapeBoundThenBranched
  | GuardShapeMonadicConditional
  deriving stock (Show, Generic)

instance Validity GuardShape

-- | One existence check whose answer decides whether the path is acted on.
data ExistenceGuard = ExistenceGuard
  { existenceGuardShape :: !GuardShape,
    existenceGuardSpan :: !Span,
    existenceGuardScope :: !ScopeKey
  }
  deriving stock (Show, Generic)

instance Validity ExistenceGuard
