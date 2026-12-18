{-# LANGUAGE LambdaCase #-}

-- | Which values base's integer types hold, as far as dividing at them goes.
module Hopinion.Check.Package.NoPartialDivision.Integer
  ( IntegerKind (..),
    integerKindOf,
    valuesAt,
  )
where

import Data.Bits ((.&.))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Numeric.Natural (Natural)

-- | Which divisors make division at one of base's integer types fail, and
-- the widths in bits it may have where it is bounded.
data IntegerKind
  = -- | Zero, and minus one for the least value.
    IntegerKindBoundedSigned !(NonEmpty Natural)
  | -- | Zero only.
    IntegerKindUnboundedSigned
  | -- | Zero only, and minus one is not a value at all.
    IntegerKindBoundedUnsigned !(NonEmpty Natural)
  | -- | Zero only, and minus one is not a value at all.
    IntegerKindUnboundedUnsigned
  deriving (Eq)

-- | 'Int' and 'Word' are only guaranteed the 32 bits every platform GHC
-- supports has, and may have 64, so they have both widths.
integerKindOf :: String -> Maybe IntegerKind
integerKindOf =
  let platform :: NonEmpty Natural
      platform = 32 :| [64]
      fixed :: Natural -> NonEmpty Natural
      fixed bits = bits :| []
   in \case
        "Int" -> Just (IntegerKindBoundedSigned platform)
        "Int8" -> Just (IntegerKindBoundedSigned (fixed 8))
        "Int16" -> Just (IntegerKindBoundedSigned (fixed 16))
        "Int32" -> Just (IntegerKindBoundedSigned (fixed 32))
        "Int64" -> Just (IntegerKindBoundedSigned (fixed 64))
        "Integer" -> Just IntegerKindUnboundedSigned
        "Word" -> Just (IntegerKindBoundedUnsigned platform)
        "Word8" -> Just (IntegerKindBoundedUnsigned (fixed 8))
        "Word16" -> Just (IntegerKindBoundedUnsigned (fixed 16))
        "Word32" -> Just (IntegerKindBoundedUnsigned (fixed 32))
        "Word64" -> Just (IntegerKindBoundedUnsigned (fixed 64))
        "Natural" -> Just IntegerKindUnboundedUnsigned
        _ -> Nothing

-- | The values an integer has at a type of this kind, one per width the type
-- may have: wrapped in two's complement where the type is bounded, as
-- 'fromInteger' and '*' wrap there.
valuesAt :: IntegerKind -> Integer -> NonEmpty Integer
valuesAt kind n =
  let unsignedAt :: Natural -> Integer
      unsignedAt bits = n .&. (2 ^ bits - 1)
      signedAt :: Natural -> Integer
      signedAt bits =
        let modulus :: Integer
            modulus = 2 ^ bits
            unsigned :: Integer
            unsigned = unsignedAt bits
         in if unsigned >= modulus `div` 2 then unsigned - modulus else unsigned
   in case kind of
        IntegerKindBoundedSigned widths -> NE.map signedAt widths
        IntegerKindUnboundedSigned -> n :| []
        IntegerKindBoundedUnsigned widths -> NE.map unsignedAt widths
        IntegerKindUnboundedUnsigned -> n :| []
