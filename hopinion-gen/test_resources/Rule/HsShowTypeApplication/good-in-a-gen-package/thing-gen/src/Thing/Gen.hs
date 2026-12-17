module Thing.Gen (describeCase) where

-- A gen package holds what tests share, so what it renders is what a failing
-- test shows.
describeCase :: Int -> String
describeCase n = concat ["case ", show n]
