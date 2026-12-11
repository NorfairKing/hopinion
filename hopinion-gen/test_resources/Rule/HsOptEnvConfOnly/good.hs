module Good where

import OptEnvConf
-- A module whose name only starts like the name of another settings parser is
-- not that parser.
import Options.ApplicativeLike (thing)
import System.Environment (setEnv, withArgs)

data Settings = Settings
  { settingsPort :: !Int
  }

instance HasParser Settings where
  settingsParser =
    Settings
      <$> setting
        [ help "port to serve on",
          reader auto,
          option,
          long "port",
          env "PORT",
          conf "port",
          metavar "PORT"
        ]

-- A test that runs the program under some settings sets them rather than
-- reading them, which the rule stays quiet about.
withPort :: IO a -> IO a
withPort act = do
  setEnv "PORT" "8080"
  withArgs ["--port", "8080"] act
