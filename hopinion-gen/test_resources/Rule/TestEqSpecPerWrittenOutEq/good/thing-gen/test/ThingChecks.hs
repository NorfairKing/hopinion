{-# LANGUAGE TypeApplications #-}

module ThingChecks (spec) where

import Test.Syd (Spec)
import Test.Syd.Validity (eqSpec)
import Thing
import Thing.Gen ()

spec :: Spec
spec = eqSpec @Written
