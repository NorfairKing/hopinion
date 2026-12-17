{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Hopinion.Check.Hs.FileExistenceToctou.Fact
  ( ExistenceCheck (..),
  )
where

import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Facts.Place

-- | One use of a function that asks whether a path exists.
data ExistenceCheck = ExistenceCheck
  { existenceCheckSpan :: !Span,
    existenceCheckScope :: !ScopeKey
  }
  deriving stock (Show, Generic)

instance Validity ExistenceCheck
