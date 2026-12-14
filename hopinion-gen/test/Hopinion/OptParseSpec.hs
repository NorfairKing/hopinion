{-# LANGUAGE TypeApplications #-}

module Hopinion.OptParseSpec (spec) where

import Hopinion.OptParse (Settings)
import OptEnvConf.Test (goldenSettingsReferenceDocumentationSpec, settingsLintSpec)
import Test.Syd

spec :: Spec
spec = do
  settingsLintSpec @Settings
  goldenSettingsReferenceDocumentationSpec @Settings "test_resources/OptParse/reference.txt" "hopinion"
