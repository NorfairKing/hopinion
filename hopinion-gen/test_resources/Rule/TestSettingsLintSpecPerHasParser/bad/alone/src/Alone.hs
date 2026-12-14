{-# LANGUAGE TypeApplications #-}

module Alone where

import Data.Version (makeVersion)
import OptEnvConf

-- Written at the type rather than inferred.
getAlone :: IO ()
getAlone = do
  _ <- runSettingsParser @Alone (makeVersion [0]) "alone"
  pure ()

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
