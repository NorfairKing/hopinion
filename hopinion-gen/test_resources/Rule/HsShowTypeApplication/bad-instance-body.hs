module BadInstanceBody where

newtype Wrapped = Wrapped Int

-- The definition of show is not a use of it, and the show in its body is.
instance Show Wrapped where
  show (Wrapped n) = concat ["Wrapped ", show n]
