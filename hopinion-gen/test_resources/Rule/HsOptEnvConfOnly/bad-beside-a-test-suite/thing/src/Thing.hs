module Thing (port) where

import System.Environment (lookupEnv)

-- A setting of the program, read by hand.
port :: IO (Maybe String)
port = lookupEnv "PORT"
