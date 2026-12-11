module Bad where

import qualified Data.Yaml as Yaml
import Data.Yaml.Config (loadYamlSettings, loadYamlSettingsArgs, useEnv)
import qualified Options.Applicative as OA
import Options.Applicative.Types (ReadM)
import System.Console.GetOpt (ArgDescr (..))
import System.Environment (getArgs, getEnvironment, lookupEnv)
import qualified System.Environment
import qualified System.Environment as Env
import System.Environment.Blank (getEnvDefault)

-- Arguments, the environment and a configuration file, each read by hand.
readSettings :: IO ()
readSettings = do
  args <- getArgs
  mPort <- lookupEnv "PORT"
  home <- Env.getEnv "HOME"
  user <- System.Environment.getEnv "USER"
  everything <- getEnvironment
  shell <- getEnvDefault "SHELL" "sh"
  config <- Yaml.decodeFileThrow (home ++ "/config.yaml")
  eitherConfig <- Yaml.decodeFileEither "config.yaml"
  warnedConfig <- Yaml.decodeFileWithWarnings "config.yaml"
  settings <- loadYamlSettings ["config.yaml"] [] useEnv
  argSettings <- loadYamlSettingsArgs [] useEnv
  pure ()
