{-# LANGUAGE TypeApplications #-}

module Hopinion.FactsSpec (spec) where

import Hopinion.Facts
import Hopinion.Facts.Gen ()
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = genValidSpec @Loc
