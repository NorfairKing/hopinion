module Thing where

data Written = Written
  deriving (Show, Eq)

instance Ord Written where
  compare _ _ = EQ
