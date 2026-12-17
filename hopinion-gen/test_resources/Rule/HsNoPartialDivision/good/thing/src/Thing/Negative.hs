{-# LANGUAGE NegativeLiterals #-}

module Thing.Negative where

import qualified Prelude as P

flipped :: P.Int -> P.Int
flipped n = P.rem n -7

-- Qualified, in backticks.
halved :: P.Int -> P.Int
halved n = n `P.div` 2
