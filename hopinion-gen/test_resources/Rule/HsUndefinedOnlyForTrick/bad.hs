{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Bad where

import Data.Word (Word32)
import Foreign.Storable (sizeOf)
import Prelude
import qualified Prelude

data Configuration = Configuration Int Bool String

-- A placeholder for a value.
port :: Int
port = undefined

-- An argument.
twice :: Int
twice = 2 * undefined

-- Qualified.
host :: String
host = Prelude.undefined

-- Bound to a variable rather than taken apart.
named :: Int
named =
  let x = undefined
   in x

-- A record pattern matches however many fields there are.
record :: ()
record =
  let Configuration {} = undefined
   in ()

-- One of the fields is named.
partly :: ()
partly =
  let Configuration _ _ _s = undefined
   in ()

-- A bang forces the binding.
forced :: ()
forced =
  let !(Configuration _ _ _) = undefined
   in ()

-- Applied to something, so not undefined alone.
applied :: ()
applied =
  let Configuration _ _ _ = undefined ()
   in ()

-- In a where clause rather than a let.
whereClause :: ()
whereClause = ()
  where
    Configuration _ _ _ = undefined

-- In a pattern guard rather than a let.
inAGuard :: ()
inAGuard
  | let Configuration _ _ _ = undefined = ()

-- In a list comprehension rather than a let.
inAComprehension :: [()]
inAComprehension = [() | let Configuration _ _ _ = undefined]

-- A lazy pattern, which a let binding without Strict does not need.
lazy :: ()
lazy =
  let ~(Configuration _ _ _) = undefined
   in ()

-- A type signature on the pattern.
signed :: ()
signed =
  let (Configuration _ _ _ :: Configuration) = undefined
   in ()

-- Standing in for a type rather than a value.
wordSize :: Int
wordSize = sizeOf (undefined :: Word32)

-- A where clause on the binding.
withWhere :: ()
withWhere =
  let Configuration _ _ _ = undefined
        where
          _unused = ()
   in ()

-- Guards on the binding.
guarded :: IO ()
guarded = do
  let Configuration _ _ _
        | True = undefined
        | otherwise = undefined
  pure ()
