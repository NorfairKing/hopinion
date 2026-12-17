module Thing where

import Data.Word (Word8)
import Foreign.C.Types (CInt)

-- toInteger is exact for every Integral type, which is what fromIntegral
-- goes through.
polymorphicToInteger :: (Integral a) => a -> Integer
polymorphicToInteger = fromIntegral

cIntToInteger :: CInt -> Integer
cIntToInteger = fromIntegral

polymorphicToRational :: (Integral a) => a -> Rational
polymorphicToRational = fromIntegral

-- A literal is converted by the compiler, not by code anybody wrote.
literal :: Word8
literal = 200
