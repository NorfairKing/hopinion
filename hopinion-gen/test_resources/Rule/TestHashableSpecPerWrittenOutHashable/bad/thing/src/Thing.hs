{-# LANGUAGE DeriveGeneric #-}

module Thing where

import Data.Hashable (Hashable (..))
import GHC.Generics (Generic)

data Written = Written
  deriving (Show, Eq)

instance Hashable Written where
  hashWithSalt salt _ = salt

-- An instance declaration with no methods is still one somebody wrote, as it is
-- for every rule that asks whether an instance is written out.
-- Deriving it anyclass is how to say that the class's defaults are all of it.
data Empty = Empty
  deriving (Show, Eq, Generic)

instance Hashable Empty
