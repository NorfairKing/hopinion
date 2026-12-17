{-# LANGUAGE LambdaCase #-}

-- | Which of base's numeric types hold every value of which others.
module Hopinion.Check.Package.NoNarrowingConversion.Representation
  ( NumericType (..),
    numericTypeName,
    numericTypeNamed,
    FloatingType (..),
    Verdict (..),
    NearestBound (..),
    RoundedSource (..),
    Destination (..),
    verdictOf,
  )
where

import Data.List (find)
import Numeric.Natural (Natural)

-- | The numeric types of base whose values this rule knows.
data NumericType
  = NumericTypeInt8
  | NumericTypeInt16
  | NumericTypeInt32
  | NumericTypeInt64
  | NumericTypeInt
  | NumericTypeWord8
  | NumericTypeWord16
  | NumericTypeWord32
  | NumericTypeWord64
  | NumericTypeWord
  | NumericTypeInteger
  | NumericTypeNatural
  | NumericTypeFloat
  | NumericTypeDouble
  | NumericTypeRational
  deriving (Eq, Enum, Bounded)

-- | The name base gives the type, which is also what the names of its
-- instances end in, apart from 'NumericTypeRational', whose instances are those
-- of @Ratio@.
numericTypeName :: NumericType -> String
numericTypeName = \case
  NumericTypeInt8 -> "Int8"
  NumericTypeInt16 -> "Int16"
  NumericTypeInt32 -> "Int32"
  NumericTypeInt64 -> "Int64"
  NumericTypeInt -> "Int"
  NumericTypeWord8 -> "Word8"
  NumericTypeWord16 -> "Word16"
  NumericTypeWord32 -> "Word32"
  NumericTypeWord64 -> "Word64"
  NumericTypeWord -> "Word"
  NumericTypeInteger -> "Integer"
  NumericTypeNatural -> "Natural"
  NumericTypeFloat -> "Float"
  NumericTypeDouble -> "Double"
  NumericTypeRational -> "Rational"

numericTypeNamed :: String -> Maybe NumericType
numericTypeNamed name = find ((== name) . numericTypeName) [minBound .. maxBound]

-- | One of base's floating point types.
data FloatingType
  = FloatingTypeFloat
  | FloatingTypeDouble

-- | What converting a value of one type to another does to it, in as much
-- detail as what to do instead depends on.
data Verdict
  = -- | Every value of the source arrives unchanged.
    VerdictKeepsEveryValue
  | -- | The target is integral and some value of the source does not fit it:
    -- it wraps, or throws where the target is 'NumericTypeNatural'.
    VerdictDoesNotFit !NearestBound
  | -- | The target is floating point, or the source 'Rational' and the target
    -- integral, and some value of the source is rounded.
    VerdictRounds !RoundedSource
  | -- | The source is floating point, so the conversion goes through
    -- 'Rational', which has no NaN and no infinities: a NaN arrives as
    -- -Infinity or as a large finite number, and an infinity can arrive as a
    -- finite number.
    VerdictThroughRational !FloatingType !Destination

-- | The nearest value of an integral type to one that does not fit it.
data NearestBound
  = -- | 'minBound' below the range and 'maxBound' above it.
    NearestBoundMinOrMax
  | -- | Zero, for a type with no upper bound, which only a negative value does
    -- not fit.
    NearestBoundZero

-- | What kind of value is rounded.
data RoundedSource
  = RoundedSourceIntegral
  | RoundedSourceRational

-- | The target of a conversion out of floating point.
data Destination
  = DestinationFloating !FloatingType
  | DestinationRational
  | DestinationIntegral

-- | What converting from the first type to the second does to a value.
verdictOf :: NumericType -> NumericType -> Verdict
verdictOf source target = case representationOf source of
  RepresentationFloating from _ ->
    VerdictThroughRational from $ case representationOf target of
      RepresentationFloating to _ -> DestinationFloating to
      RepresentationRational -> DestinationRational
      RepresentationIntegral _ _ -> DestinationIntegral
  RepresentationIntegral _ possible
    | source == target -> VerdictKeepsEveryValue
    | otherwise -> case representationOf target of
        RepresentationIntegral guaranteed _
          | possible `within` guaranteed -> VerdictKeepsEveryValue
          | otherwise -> VerdictDoesNotFit (maybe NearestBoundZero (const NearestBoundMinOrMax) (extentHigh guaranteed))
        RepresentationFloating _ exact
          | possible
              `within` Extent
                { extentLow = Just (negate exact),
                  extentHigh = Just exact
                } ->
              VerdictKeepsEveryValue
          | otherwise -> VerdictRounds RoundedSourceIntegral
        RepresentationRational -> VerdictKeepsEveryValue
  RepresentationRational -> case representationOf target of
    RepresentationRational -> VerdictKeepsEveryValue
    RepresentationIntegral _ _ -> VerdictRounds RoundedSourceRational
    RepresentationFloating _ _ -> VerdictRounds RoundedSourceRational

-- | The values of a numeric type, as far as converting to and from it goes.
data Representation
  = -- | The values it is guaranteed to hold on every platform, and the values
    -- it may hold on some.
    -- A conversion keeps every value when the most the source may hold is
    -- within the least the target is guaranteed to.
    RepresentationIntegral !Extent !Extent
  | -- | Floating point, which of the two, and the magnitude up to which it
    -- holds every integer.
    RepresentationFloating !FloatingType !Integer
  | RepresentationRational

-- | A range of integers, unbounded on a side that is Nothing.
data Extent = Extent
  { extentLow :: !(Maybe Integer),
    extentHigh :: !(Maybe Integer)
  }

within :: Extent -> Extent -> Bool
within inner outer =
  let atLeast :: Maybe Integer -> Maybe Integer -> Bool
      atLeast mi = \case
        Nothing -> True
        Just o -> maybe False (>= o) mi
      atMost :: Maybe Integer -> Maybe Integer -> Bool
      atMost mi = \case
        Nothing -> True
        Just o -> maybe False (<= o) mi
   in atLeast (extentLow inner) (extentLow outer) && atMost (extentHigh inner) (extentHigh outer)

-- | 'Int' and 'Word' are only guaranteed what every platform GHC supports
-- has, which is at least 32 bits, and may be 64.
representationOf :: NumericType -> Representation
representationOf =
  let signed :: Natural -> Extent
      signed bits =
        let half :: Integer
            half = (2 ^ bits) `div` 2
         in Extent
              { extentLow = Just (negate half),
                extentHigh = Just (half - 1)
              }
      unsigned :: Natural -> Extent
      unsigned bits =
        Extent
          { extentLow = Just 0,
            extentHigh = Just (2 ^ bits - 1)
          }
      fixed :: Extent -> Representation
      fixed e = RepresentationIntegral e e
   in \case
        NumericTypeInt8 -> fixed (signed 8)
        NumericTypeInt16 -> fixed (signed 16)
        NumericTypeInt32 -> fixed (signed 32)
        NumericTypeInt64 -> fixed (signed 64)
        NumericTypeInt -> RepresentationIntegral (signed 32) (signed 64)
        NumericTypeWord8 -> fixed (unsigned 8)
        NumericTypeWord16 -> fixed (unsigned 16)
        NumericTypeWord32 -> fixed (unsigned 32)
        NumericTypeWord64 -> fixed (unsigned 64)
        NumericTypeWord -> RepresentationIntegral (unsigned 32) (unsigned 64)
        NumericTypeInteger ->
          fixed
            Extent
              { extentLow = Nothing,
                extentHigh = Nothing
              }
        NumericTypeNatural ->
          fixed
            Extent
              { extentLow = Just 0,
                extentHigh = Nothing
              }
        NumericTypeFloat -> RepresentationFloating FloatingTypeFloat (2 ^ (24 :: Integer))
        NumericTypeDouble -> RepresentationFloating FloatingTypeDouble (2 ^ (53 :: Integer))
        NumericTypeRational -> RepresentationRational
