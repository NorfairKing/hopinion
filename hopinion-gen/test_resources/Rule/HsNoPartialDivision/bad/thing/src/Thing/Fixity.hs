module Thing.Fixity where

import Prelude hiding ((<>))
import qualified Prelude

infixr 8 <>

-- An operator spelled like Prelude's, binding tighter than division.
(<>) :: Int -> Int -> Int
(<>) = (Prelude.+)

-- The divisor is 2 <> e, which can be zero.
shifted :: Int -> Int -> Int
shifted n e = n `div` 2 <> e
