{-# LANGUAGE TypeApplications #-}

-- A golden of the documentation is a different obligation, and does not meet
-- this one.
module ThingChecks (spec) where

import OptEnvConf.Test (goldenSettingsReferenceDocumentationSpec)
import Test.Syd (Spec)
import Thing

spec :: Spec
spec = goldenSettingsReferenceDocumentationSpec @Settings "test_resources/reference.txt" "thing"
