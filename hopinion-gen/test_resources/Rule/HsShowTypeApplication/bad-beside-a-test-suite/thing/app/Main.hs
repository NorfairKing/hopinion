module Main (main) where

-- A program's output is read as much as a library's is.
main :: IO ()
main = putStrLn (show (length "app"))
