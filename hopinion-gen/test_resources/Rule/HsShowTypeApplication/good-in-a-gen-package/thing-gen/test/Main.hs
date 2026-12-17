module Main (main) where

import Thing.Gen (describeCase)

main :: IO ()
main = putStrLn (describeCase (length (show True)))
