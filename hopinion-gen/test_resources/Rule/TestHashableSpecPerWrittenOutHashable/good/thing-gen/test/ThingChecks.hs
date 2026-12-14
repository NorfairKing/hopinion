{-# LANGUAGE TypeApplications #-}

module ThingChecks (spec) where

import Test.Syd (Spec)
import Test.Syd.Validity.Hashable (hashableSpec)
import Thing
import Thing.Gen ()

spec :: Spec
spec = hashableSpec @Written
