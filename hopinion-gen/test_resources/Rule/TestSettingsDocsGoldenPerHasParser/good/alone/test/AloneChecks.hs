{-# LANGUAGE TypeApplications #-}

-- A package with no gen package keeps its tests in its own test suite.
module AloneChecks (spec) where

import Alone
import OptEnvConf.Test (goldenSettingsReferenceDocumentationSpec)
import Test.Syd (Spec)

spec :: Spec
spec = goldenSettingsReferenceDocumentationSpec @Alone "test_resources/reference.txt" "alone"
