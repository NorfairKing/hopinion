module Main (main) where

import System.Environment (lookupEnv)

-- A test suite has no settings to document, so what it reads of its
-- environment is plumbing, such as the PATH it hands on to a script.
main :: IO ()
main = do
  mPath <- lookupEnv "PATH"
  print mPath
