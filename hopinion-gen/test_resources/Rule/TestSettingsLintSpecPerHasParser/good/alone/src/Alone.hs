{-# LANGUAGE TypeApplications #-}

module Alone where

import Data.Version (makeVersion)
import OptEnvConf

getAlone :: IO Alone
getAlone = runSettingsParser @Alone (makeVersion [0]) "alone"

data Alone = Alone
  { alonePort :: !Int
  }

instance HasParser Alone where
  settingsParser =
    Alone
      <$> setting
        [ help "The port to listen on",
          reader auto,
          option,
          long "port",
          metavar "PORT"
        ]
