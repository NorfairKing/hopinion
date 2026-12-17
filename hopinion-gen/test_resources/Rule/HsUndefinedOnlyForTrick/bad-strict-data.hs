{-# LANGUAGE StrictData #-}

module BadStrictData where

data Configuration = Configuration Int Bool String

-- StrictData leaves let bindings lazy, so the ~ says nothing.
describe :: Configuration -> String
describe (Configuration n b s) =
  let ~(Configuration _ _ _) = undefined
   in concat [show n, show b, s]
