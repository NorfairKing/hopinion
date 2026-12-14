{-# LANGUAGE TypeApplications #-}

-- A lint of the parser is a different obligation, and does not meet this one.
module ThingChecks (spec) where

import OptEnvConf.Test (settingsLintSpec)
import Test.Syd (Spec)
import Thing

spec :: Spec
spec = settingsLintSpec @Settings
