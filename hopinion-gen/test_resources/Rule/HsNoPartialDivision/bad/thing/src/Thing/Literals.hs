{-# LANGUAGE NegativeLiterals #-}

module Thing.Literals where

import qualified Prelude as P

byMinusOne :: P.Int -> P.Int
byMinusOne n = P.div n -1

byHexZero :: P.Int -> P.Int
byHexZero n = P.div n 0x0
