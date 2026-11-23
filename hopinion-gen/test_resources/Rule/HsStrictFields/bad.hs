{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

module Bad where

data Point = Point
  { pointX :: Int,
    pointY :: !Int
  }

data Pair = Pair Int !Int

data Name = Name
  { nameFirst, nameLast :: String
  }

data Commented = Commented
  { -- | Documented, and strict.
    commentedKey :: !Int,
    commentedValue :: Int
  }

data Trailing = Trailing
  { trailingKey :: !Int, -- About the key.
    trailingValue :: Int
  }

-- | About the type rather than its field.
data Described = Described Int

data Expr where
  ExprLit :: Int -> Expr

data family Keyed k

data instance Keyed Int = KeyedInt Int
