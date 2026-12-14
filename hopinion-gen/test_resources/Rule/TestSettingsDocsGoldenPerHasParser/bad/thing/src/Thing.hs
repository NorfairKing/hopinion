module Thing where

import Data.Version (makeVersion)
import OptEnvConf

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

newtype Tool = Tool
  { toolName :: String
  }

instance HasParser Tool where
  settingsParser =
    Tool
      <$> setting
        [ help "A name",
          reader str,
          option,
          long "name",
          metavar "NAME"
        ]
