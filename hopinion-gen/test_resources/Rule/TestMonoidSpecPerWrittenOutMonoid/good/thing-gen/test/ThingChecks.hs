{-# LANGUAGE TypeApplications #-}

module ThingChecks (spec) where

import Test.Syd (Spec)
import Test.Syd.Validity (monoidSpec)
import Thing
import Thing.Gen ()

spec :: Spec
spec = monoidSpec @Written
