module Thing where

perPerson :: Int -> Int -> Int
perPerson total people = total `div` people

remainder :: Int -> Int -> Int
remainder total people = mod total people

byZero :: Int -> Int
byZero n = quot n 0

byMinusOne :: Int -> Int
byMinusOne n = rem n (-1)

halves :: [Int] -> [Int]
halves = map (`div` 2) . zipWith div [10, 20]

partial :: Int -> Int -> Int
partial n = div n

leftSection :: Int -> Int
leftSection = (100 `div`)

rightSection :: Int -> Int -> Int
rightSection n = (`mod` n)

chunks :: Int -> Int -> (Int, Int)
chunks n size = n `divMod` size

digits :: Int -> Int -> (Int, Int)
digits n base = quotRem n base

-- The divisor is 2 ^ e, because ^ binds tighter than div.
tighter :: Int -> Int -> Int
tighter n e = n `div` 2 ^ e

secondsPerMinute :: Int
secondsPerMinute = 60

named :: Int -> Int
named seconds = seconds `div` secondsPerMinute

parenthesised :: Int -> Int -> Int
parenthesised n d = (div) n d

byNegatedZero :: Int -> Int
byNegatedZero n = n `div` (-0)
