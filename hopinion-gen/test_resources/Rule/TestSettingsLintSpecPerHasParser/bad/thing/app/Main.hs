-- Called in an executable rather than in the library, and at a type the
-- pattern decides.
module Main (main) where

import Data.Version (makeVersion)
import OptEnvConf (runSettingsParser)
import Thing (Tool (..))

main :: IO ()
main = do
  Tool _ <- runSettingsParser (makeVersion [0]) "tool"
  pure ()
