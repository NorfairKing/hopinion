module Main (main) where

-- What a test renders is what its failure shows a reader.
main :: IO ()
main = putStrLn (show (length "test"))
