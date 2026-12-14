module Alone where

import Database.Persist (PersistField (..))

newtype Alone = Alone Int

instance PersistField Alone where
  toPersistValue (Alone n) = toPersistValue n
  fromPersistValue v = Alone <$> fromPersistValue v
