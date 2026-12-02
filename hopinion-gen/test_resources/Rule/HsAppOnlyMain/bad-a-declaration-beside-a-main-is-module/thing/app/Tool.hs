module Tool (main) where

import Thing (run)

twice :: IO () -> IO ()
twice act = act >> act

main :: IO ()
main = run
