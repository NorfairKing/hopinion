{-# LANGUAGE TypeApplications #-}

module ThingChecks (spec) where

import OptEnvConf.Test (settingsLintSpec)
import Test.Syd (Spec)
import Thing

spec :: Spec
spec = settingsLintSpec @Settings
