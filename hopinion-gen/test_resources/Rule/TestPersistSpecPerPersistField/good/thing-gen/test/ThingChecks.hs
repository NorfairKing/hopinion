{-# LANGUAGE TypeApplications #-}

module ThingChecks (spec) where

import Test.Syd (Spec)
import Test.Syd.Validity.Persist (persistSpec)
import Thing
import Thing.Gen ()

spec :: Spec
spec = do
  persistSpec @Written
  persistSpec @Colour
