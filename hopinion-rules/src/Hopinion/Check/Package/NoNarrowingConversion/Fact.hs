{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Package.NoNarrowingConversion.Fact
  ( Conversion (..),
    ConversionFunction (..),
    conversionFunctionName,
    conversionFunctionNamed,
  )
where

import Data.List (find)
import Data.Text (Text)
import Hopinion.Facts.Name
import Hopinion.Facts.Place

-- | One use of a numeric conversion function, by name.
--
-- The span is the name alone, because that is the code the compiler records
-- the instances it was used at on.
data Conversion = Conversion
  { conversionFunction :: !ConversionFunction,
    conversionSpan :: !Span,
    -- | The declaration it is written in, if any, which is what a suppression
    -- names.
    conversionDecl :: !(Maybe DeclName)
  }

data ConversionFunction
  = ConversionFunctionFromIntegral
  | ConversionFunctionFromInteger
  | ConversionFunctionRealToFrac
  | ConversionFunctionFromRational
  deriving (Enum, Bounded)

conversionFunctionName :: ConversionFunction -> Text
conversionFunctionName = \case
  ConversionFunctionFromIntegral -> "fromIntegral"
  ConversionFunctionFromInteger -> "fromInteger"
  ConversionFunctionRealToFrac -> "realToFrac"
  ConversionFunctionFromRational -> "fromRational"

conversionFunctionNamed :: Text -> Maybe ConversionFunction
conversionFunctionNamed name = find ((== name) . conversionFunctionName) [minBound .. maxBound]
