{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE Strict #-}

module GoodStrict where

data Configuration = Configuration Int Bool String

-- Under Strict a let binding is forced unless its pattern is lazy.
describe :: Configuration -> String
describe (Configuration n b s) =
  let ~(Configuration _ _ _) = undefined
   in concat [show n, show b, s]

-- The same in a let statement of a do-block.
printConfiguration :: Configuration -> IO ()
printConfiguration (Configuration n _ _) = do
  let ~(Configuration _ _ _) = undefined
  print n

-- In a rec block.
printInARecBlock :: Configuration -> IO ()
printInARecBlock (Configuration n _ _) = do
  rec let ~(Configuration _ _ _) = undefined
  print n
