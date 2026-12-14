module Thing where

data Written = Written
  deriving (Show)

instance Eq Written where
  _ == _ = True
