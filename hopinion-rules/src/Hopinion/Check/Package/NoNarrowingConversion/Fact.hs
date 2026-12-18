{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Package.NoNarrowingConversion.Fact
  ( Conversion (..),
    NamedConversion (..),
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

-- | A definition whose one equation is a conversion function and nothing
-- else, applied to its one argument or not.
--
-- Whether its signature names one type to another is answered from the
-- module's @.hie@ file, by the name it binds.
data NamedConversion = NamedConversion
  { -- | The conversion function's name, the same span as its 'Conversion'.
    namedConversionSpan :: !Span,
    -- | The name the definition binds, where it binds it.
    namedConversionBinder :: !Span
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
