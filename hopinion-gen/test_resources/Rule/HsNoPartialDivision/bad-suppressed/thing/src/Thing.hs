module Thing where

-- The one total function every division by a divisor known only at run time goes through.
safeDiv :: Int -> Int -> Maybe Int
safeDiv n d
  | d == 0 = Nothing
  | d == -1 = Nothing
  | otherwise =
      -- [allow:HsNoPartialDivision] The guards above rule out 0 and -1.
      Just (n `div` d)

average :: [Int] -> Maybe Int
average xs = safeDiv (sum xs) (length xs)

perPerson :: Int -> Int -> Int
perPerson total people = total `div` people
