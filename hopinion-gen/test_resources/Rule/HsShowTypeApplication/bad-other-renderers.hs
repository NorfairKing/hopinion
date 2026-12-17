module BadOtherRenderers where

import Debug.Trace (traceShow)

report :: Int -> IO ()
report n = print n

traced :: Int -> Int
traced n = traceShow n n

prefixed :: Int -> ShowS
prefixed n = showString "n = " . shows n

infixed :: Int -> String
infixed n = n `shows` ""
