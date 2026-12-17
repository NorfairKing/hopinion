module WrittenEqOfOtherShapes where

import Remote (Remote, remoteUrl)

newtype Meters = Meters Double

-- A newtype derives Eq through its field, which compares the same way.
instance Eq Meters where
  Meters a == Meters b = a == b

-- A type from another module can only derive Eq in a declaration of its own.
instance Eq Remote where
  a == b = remoteUrl a == remoteUrl b
