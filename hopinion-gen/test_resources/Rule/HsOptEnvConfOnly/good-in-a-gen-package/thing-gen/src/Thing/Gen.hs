module Thing.Gen (syntaxDefinitions) where

import System.Environment (lookupEnv)

-- A gen package holds what tests share, so it reads what the build set for
-- the tests rather than a setting of a program.
syntaxDefinitions :: IO (Maybe String)
syntaxDefinitions = lookupEnv "SYNTAX_DEFINITIONS"
