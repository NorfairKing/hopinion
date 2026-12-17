{-# LANGUAGE LexicalNegation #-}

module Thing.Negation where

import qualified Prelude as P

byMinusOne :: P.Int -> P.Int
byMinusOne n = n `P.div` -1

qualified :: P.Int -> P.Int -> P.Int
qualified a b = a `P.mod` b
