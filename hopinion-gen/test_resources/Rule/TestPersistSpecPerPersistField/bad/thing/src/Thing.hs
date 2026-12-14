{-# LANGUAGE TemplateHaskell #-}

module Thing where

import Database.Persist (PersistField (..))
import Database.Persist.TH (derivePersistField)

newtype Written = Written Int

instance PersistField Written where
  toPersistValue (Written n) = toPersistValue n
  fromPersistValue v = Written <$> fromPersistValue v

-- The instance is generated, and the type is this package's all the same.
data Colour = Red | Green
  deriving (Show, Read)

derivePersistField "Colour"
