module Thing where

import Data.Version (makeVersion)
import OptEnvConf

-- The type the program runs, and so the one whose parser is tested.
getSettings :: IO Settings
getSettings = runSettingsParser (makeVersion [0]) "thing"

data Settings = Settings
  { settingsPort :: !Int,
    settingsLog :: !Log
  }

instance HasParser Settings where
  settingsParser =
    Settings
      <$> setting
        [ help "The port to listen on",
          reader auto,
          option,
          long "port",
          metavar "PORT"
        ]
      <*> settingsParser

-- A part of the parser the program runs, which testing that parser tests.
newtype Log = Log
  { logVerbose :: Bool
  }

instance HasParser Log where
  settingsParser =
    Log
      <$> setting
        [ help "Say more",
          switch True,
          long "verbose",
          value False
        ]

-- A parser no program runs.
newtype Unrun = Unrun
  { unrunName :: String
  }

instance HasParser Unrun where
  settingsParser =
    Unrun
      <$> setting
        [ help "A name",
          reader str,
          option,
          long "name",
          metavar "NAME"
        ]
