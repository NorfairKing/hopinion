{-# LANGUAGE LambdaCase #-}

-- | Which of base's numeric types hold every value of which others.
module Hopinion.Check.Package.NoNarrowingConversion.Representation
  ( NumericType (..),
    numericTypeName,
    numericTypeNamed,
    Verdict (..),
    verdictOf,
  )
where

import Data.List (find)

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

-- | What converting a value of one type to another does to it.
data Verdict
  = -- | Every value of the source arrives unchanged.
    VerdictKeepsEveryValue
  | -- | Some value of the source does not fit the target, and arrives as
    -- another value, or throws where the target is 'NumericTypeNatural'.
    VerdictNarrows
  | -- | The source is floating point, so the conversion goes through
    -- 'Rational', which has no NaN and no infinities: a NaN arrives as
    -- -Infinity or as a large finite number, and an infinity can arrive as a
    -- finite number.
    VerdictThroughRational

-- | What converting from the first type to the second does to a value.
verdictOf :: NumericType -> NumericType -> Verdict
verdictOf source target = case representationOf source of
  RepresentationFloating _ -> VerdictThroughRational
  RepresentationIntegral _ possible
    | source == target -> VerdictKeepsEveryValue
    | otherwise -> verdictBy $ case representationOf target of
        RepresentationIntegral guaranteed _ -> possible `within` guaranteed
        RepresentationFloating exact ->
          possible
            `within` Extent
              { extentLow = Just (negate exact),
                extentHigh = Just exact
              }
        RepresentationRational -> True
  RepresentationRational -> verdictBy $ case representationOf target of
    RepresentationRational -> True
    RepresentationIntegral _ _ -> False
    RepresentationFloating _ -> False

verdictBy :: Bool -> Verdict
verdictBy = \case
  True -> VerdictKeepsEveryValue
  False -> VerdictNarrows

-- | The values of a numeric type, as far as converting to and from it goes.
data Representation
  = -- | The values it is guaranteed to hold on every platform, and the values
    -- it may hold on some.
    -- A conversion keeps every value when the most the source may hold is
    -- within the least the target is guaranteed to.
    RepresentationIntegral !Extent !Extent
  | -- | Floating point, with the magnitude up to which it holds every integer.
    RepresentationFloating !Integer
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
  let signed :: Integer -> Extent
      signed bits =
        Extent
          { extentLow = Just (negate (2 ^ (bits - 1))),
            extentHigh = Just (2 ^ (bits - 1) - 1)
          }
      unsigned :: Integer -> Extent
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
        NumericTypeFloat -> RepresentationFloating (2 ^ (24 :: Integer))
        NumericTypeDouble -> RepresentationFloating (2 ^ (53 :: Integer))
        NumericTypeRational -> RepresentationRational
