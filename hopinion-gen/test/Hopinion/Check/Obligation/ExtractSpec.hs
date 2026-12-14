{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Hopinion.Check.Obligation.ExtractSpec (spec) where

import Hopinion.Check.Obligation.Extract
import Hopinion.Check.Obligation.Fact
import Hopinion.Parse
import Path (relfile)
import Test.Syd

spec :: Spec
spec =
  describe "templateHaskellOf" $ do
    it "finds a top-level splice written without a dollar" $ do
      parsed <-
        parseHaskellModule
          ParseInput
            { parseInputRelPath = [relfile|src/Fixture.hs|],
              parseInputDefaultExtensions = [],
              parseInputSource =
                "{-# LANGUAGE TemplateHaskell #-}\nmodule Fixture where\n\nderivePersistField \"Colour\"\n"
            }
          >>= either (fail . show) pure
      templateHaskellOf parsed `shouldBe` TemplateHaskellUseSplices

    it "finds a splice written with a dollar" $ do
      parsed <-
        parseHaskellModule
          ParseInput
            { parseInputRelPath = [relfile|src/Fixture.hs|],
              parseInputDefaultExtensions = [],
              parseInputSource =
                "{-# LANGUAGE TemplateHaskell #-}\nmodule Fixture where\n\nx :: Int\nx = $(lift (1 :: Int))\n"
            }
          >>= either (fail . show) pure
      templateHaskellOf parsed `shouldBe` TemplateHaskellUseSplices

    it "tells a quasiquote inside a declaration from a splice" $ do
      parsed <-
        parseHaskellModule
          ParseInput
            { parseInputRelPath = [relfile|src/Fixture.hs|],
              parseInputDefaultExtensions = [],
              parseInputSource =
                "{-# LANGUAGE QuasiQuotes #-}\nmodule Fixture where\n\nx :: Path Rel File\nx = [relfile|foo.txt|]\n"
            }
          >>= either (fail . show) pure
      templateHaskellOf parsed `shouldBe` TemplateHaskellUseQuasiQuotes

    it "finds nothing in a module without Template Haskell" $ do
      parsed <-
        parseHaskellModule
          ParseInput
            { parseInputRelPath = [relfile|src/Fixture.hs|],
              parseInputDefaultExtensions = [],
              parseInputSource = "module Fixture where\n\nx :: Int\nx = 1\n"
            }
          >>= either (fail . show) pure
      templateHaskellOf parsed `shouldBe` TemplateHaskellUseNone
