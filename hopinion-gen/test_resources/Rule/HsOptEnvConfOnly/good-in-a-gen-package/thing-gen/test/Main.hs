module Main (main) where

import System.Environment (lookupEnv)
import Thing.Gen (syntaxDefinitions)

main :: IO ()
main = do
  mPath <- lookupEnv "PATH"
  mDefinitions <- syntaxDefinitions
  print (mPath, mDefinitions)
