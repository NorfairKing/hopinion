module Thing where

newtype Written = Written [Int]
  deriving (Show, Eq)

instance Semigroup Written where
  Written a <> Written b = Written (a ++ b)

instance Monoid Written where
  mempty = Written []
