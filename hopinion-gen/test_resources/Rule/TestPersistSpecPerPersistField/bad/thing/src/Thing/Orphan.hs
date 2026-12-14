{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- The compiler writes the body, and the type is another package's, but
-- deriving this instance here is a choice this package made.
module Thing.Orphan where

import Data.Monoid (Sum (..))
import Database.Persist (PersistField)

deriving newtype instance PersistField (Sum Int)
