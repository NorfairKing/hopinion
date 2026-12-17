{-# LANGUAGE StrictData #-}

module GoodStrictData where

data Configuration = Configuration Int Bool String

-- StrictData makes fields strict, not let bindings, so the binding stays lazy.
describe :: Configuration -> String
describe (Configuration n b s) =
  let Configuration _ _ _ = undefined
   in concat [show n, show b, s]
