{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE Strict #-}

module BadStrict where

data Configuration = Configuration Int Bool String

-- Under Strict this binding is forced, so undefined throws.
describe :: Configuration -> String
describe (Configuration n b s) =
  let Configuration _ _ _ = undefined
   in concat [show n, show b, s]

-- The same in a let statement of a do-block.
printConfiguration :: Configuration -> IO ()
printConfiguration (Configuration n _ _) = do
  let Configuration _ _ _ = undefined
  print n

-- Lazy, but one of the fields is named.
named :: ()
named =
  let ~(Configuration _ x _) = undefined
   in ()

-- Lazy, but a record pattern.
record :: ()
record =
  let ~Configuration {} = undefined
   in ()

-- Lazy outside, forced inside.
forcedInside :: ()
forcedInside =
  let ~(!(Configuration _ _ _)) = undefined
   in ()

-- In a rec block, without the ~.
printInARecBlock :: Configuration -> IO ()
printInARecBlock (Configuration n _ _) = do
  rec let Configuration _ _ _ = undefined
  print n
