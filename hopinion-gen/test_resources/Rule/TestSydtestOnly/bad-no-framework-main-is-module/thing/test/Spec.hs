module Spec (main) where

import Helper (four)
import Thing (double)

main :: IO ()
main = if double 2 == four then pure () else fail "double is wrong"
