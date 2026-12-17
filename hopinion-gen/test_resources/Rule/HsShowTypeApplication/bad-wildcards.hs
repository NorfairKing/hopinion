{-# LANGUAGE TypeApplications #-}

module BadWildcards where

-- A wildcard anywhere in the type leaves that part of it to inference.
describeWild :: Int -> String
describeWild = show @_

describeParenthesised :: Int -> String
describeParenthesised = show @(_)

describeList :: [Int] -> String
describeList = show @[_]

describeMaybe :: Maybe Int -> String
describeMaybe = show @(Maybe _)
