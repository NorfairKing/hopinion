{-# LANGUAGE OverloadedStrings #-}

module Thing where

import Data.ByteString (ByteString)

firstOfPair :: (ByteString, Int) -> Bool
firstOfPair ("first", _) = True
firstOfPair _ = False

class Named a where
  name :: a -> ByteString

instance Named Bool where
  name _ = "bool"

withWhere :: ByteString
withWhere = greeting
  where
    greeting = "hello"

isGet :: ByteString -> Bool
isGet method
  | method == "GET" = True
  | otherwise = False

methods :: [ByteString]
methods = ["GET", "POST"]

annotated :: Int
annotated = length (show ("x" :: ByteString))
