module Thing where

import Data.Int (Int32, Int8)
import Data.Word (Word32, Word8)
import Numeric.Natural (Natural)
import qualified Prelude as P
import Prelude

rationalToFloat :: Rational -> Float
rationalToFloat = fromRational

-- A Natural throws for a negative number rather than wrapping it.
intToNatural :: Int -> Natural
intToNatural = fromIntegral

integerToNatural :: Integer -> Natural
integerToNatural = fromInteger

wordToInt :: Word -> Int
wordToInt = fromIntegral

-- An Int is only guaranteed 32 bits, one of which is the sign.
word32ToInt :: Word32 -> Int
word32ToInt = fromIntegral

int8ToWord8 :: Int8 -> Word8
int8ToWord8 = fromIntegral

naturalToWord :: Natural -> Word
naturalToWord = fromIntegral

int32ToFloat :: Int32 -> Float
int32ToFloat = fromIntegral

qualified :: Int -> Word8
qualified = P.fromIntegral

-- The rule does not know the value, only the types.
five :: Word8
five = fromInteger 5

doubleToRational :: Double -> Rational
doubleToRational = realToFrac
