{-# LANGUAGE TypeApplications #-}

module ThingChecks (spec) where

import Thing

spec :: IO ()
spec = do
  genValidSpec @Plain
  genValidSpec @Standalone
  genValidSpec @Stocked
  genValidSpec @Wrapped
  genValidSpec @AnyOf
  genValidSpec @ViaCodec
  genValidSpec @(Allowed Int)
