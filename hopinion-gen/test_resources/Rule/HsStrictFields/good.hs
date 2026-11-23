{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}

module Good where

import Data.Map (Map)

data Point = Point
  { pointX :: !Int,
    pointY :: !Int
  }

data Pair = Pair !Int !Int

data Shape
  = ShapeCircle !Double
  | ShapeRectangle {-# UNPACK #-} !Double !Double

data Memo = Memo
  { memoKey :: !Int,
    -- | Lazy, so that a memo nobody reads never computes its table.
    memoTable :: Map Int Int
  }

data Memos = Memos
  { -- | Lazy, so that a memo nobody reads never computes its table.
    memosTable :: Map Int Int,
    memosKey :: !Int
  }

data Stream = Stream !Int Stream -- Lazy, so that a stream can be infinite.

data Tree = Tree
  { treeValue :: !Int,
    treeChildren :: [Tree]
    -- ^ Lazy, so that a tree can be unfolded as it is read.
  }

data Expr where
  ExprLit :: !Int -> Expr
  ExprAdd :: !Expr -> !Expr -> Expr

data family Keyed k

data instance Keyed Int = KeyedInt !Int

newtype Wrapper = Wrapper {unWrapper :: Int}
