module Thing where

import Data.Int (Int32, Int8)
import Data.Word (Word32, Word8)
import Numeric.Natural (Natural)
import qualified Prelude as P
import Prelude

rationalsToFloats :: [Rational] -> [Float]
rationalsToFloats = map fromRational

-- A Natural throws for a negative number rather than wrapping it.
intsToNaturals :: [Int] -> [Natural]
intsToNaturals = map fromIntegral

integersToNaturals :: [Integer] -> [Natural]
integersToNaturals = map fromInteger

wordsToInts :: [Word] -> [Int]
wordsToInts = map fromIntegral

-- An Int is only guaranteed 32 bits, one of which is the sign.
word32sToInts :: [Word32] -> [Int]
word32sToInts = map fromIntegral

int8sToWord8s :: [Int8] -> [Word8]
int8sToWord8s = map fromIntegral

naturalsToWords :: [Natural] -> [Word]
naturalsToWords = map fromIntegral

int32sToFloats :: [Int32] -> [Float]
int32sToFloats = map fromIntegral

qualified :: [Int] -> [Word8]
qualified = map P.fromIntegral

-- The rule does not know the value, only the types.
five :: Word8
five = fromInteger 5

doublesToRationals :: [Double] -> [Rational]
doublesToRationals = map realToFrac
