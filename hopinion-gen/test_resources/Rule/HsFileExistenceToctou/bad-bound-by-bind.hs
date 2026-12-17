{-# LANGUAGE LambdaCase #-}

module Bad where

import Path
import Path.IO

-- Handed to a branch by >>= rather than bound by name first.
filesIn :: Path Abs Dir -> IO [Path Abs File]
filesIn ad =
  doesDirExist ad >>= \case
    False -> pure []
    True -> snd <$> listDir ad
