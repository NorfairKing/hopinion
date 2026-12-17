{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Thing where

import Data.Functor.Identity (Identity (..))
import Data.Int (Int64)
import Data.Word (Word8)
import Numeric.Natural (Natural)

newtype Cents = Cents Int
  deriving (Show, Eq, Ord, Enum, Num, Real, Integral)

type Count = Int

perByte :: Word8 -> Word8 -> Word8
perByte total parts = total `div` parts

bigRemainder :: Integer -> Integer -> Integer
bigRemainder n d = rem n d

wide :: Int64 -> Int64 -> (Int64, Int64)
wide n d = n `divMod` d

perCent :: Cents -> Cents -> Cents
perCent total parts = quot total parts

wrapped :: Identity Int -> Identity Int -> Identity Int
wrapped n d = n `mod` d

synonym :: Count -> Count -> Count
synonym n d = n `div` d

polymorphic :: (Integral a) => a -> a -> a
polymorphic n d = n `quot` d

applied :: Int -> Int
applied n = div n $ 2

natural :: Natural -> Natural
natural n = div n (-1)

negatedInteger :: Integer -> Integer
negatedInteger n = n `quot` (-1)

negatedPair :: Int -> (Int, Int)
negatedPair n = quotRem n (-1)

remainderByMinusOne :: Int -> Int
remainderByMinusOne n = n `mod` (-1)

polymorphicByMinusOne :: (Integral a) => a -> a
polymorphicByMinusOne n = div n (-1)
