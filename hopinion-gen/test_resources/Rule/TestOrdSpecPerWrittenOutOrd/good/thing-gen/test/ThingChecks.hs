{-# LANGUAGE TypeApplications #-}

module ThingChecks (spec) where

import Test.Syd (Spec)
import Test.Syd.Validity (ordSpec)
import Thing
import Thing.Gen ()

spec :: Spec
spec = ordSpec @Written
