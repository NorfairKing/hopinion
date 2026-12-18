{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Hopinion.Check.Package.NoPartialDivision.Fact
  ( DivisionSite (..),
    DivisionForm (..),
    DivisorLiteral (..),
    LiteralDivisor (..),
    LiteralProduct (..),
    multiplied,
    negated,
    DivisorBinding (..),
    BindingScope (..),
    integerDivisorLiteral,
    fractionalDivisorLiteral,
    DivisionFunction (..),
    IntegerDivision (..),
    NonzeroDivision (..),
    divisionFunctions,
    divisionFunctionName,
    divisionFunctionNamed,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as T
import Data.Validity
import Database.Persist.Sql (PersistField (..), PersistFieldSql (..), SqlType (..))
import GHC.Generics (Generic)
import Hopinion.Facts.Name
import Hopinion.Facts.Place

-- | One use of a variable spelled like one of the partial division functions.
--
-- Spelled like, because which function a name refers to takes the compiler,
-- and so does what its divisor is: an infix use's divisor depends on fixities
-- the parser does not have.
-- The span is the name alone, backticks included, because that is the code
-- the compiler resolved.
data DivisionSite = DivisionSite
  { divisionSiteFunction :: !Text,
    divisionSiteSpan :: !Span,
    divisionSiteForm :: !DivisionForm,
    -- | The declaration it is written in, if any, which is what a suppression
    -- names.
    divisionSiteDecl :: !(Maybe DeclName)
  }

-- | How a use is written, which says where its divisor is: the second
-- argument of a function written prefix, and the right operand of an
-- operator.
--
-- Read off the parse, because a right section and a function applied to one
-- argument look alike to the compiler.
data DivisionForm
  = DivisionFormPrefix
  | DivisionFormOperator
  deriving stock (Show, Eq, Enum, Bounded, Generic)

instance Validity DivisionForm

-- [allow:TestPersistSpecPerPersistField] Its persistSpec is in
-- hopinion-gen's FactsSpec, which tests the facts of hopinion-rules as well as
-- hopinion.
-- The rule looks for one in a package called hopinion-rules-gen instead.
instance PersistField DivisionForm where
  toPersistValue = toPersistValue . divisionFormText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a division form") Right (lookup t [(divisionFormText f, f) | f <- [minBound .. maxBound]])

instance PersistFieldSql DivisionForm where
  sqlType _ = SqlString

divisionFormText :: DivisionForm -> Text
divisionFormText = \case
  DivisionFormPrefix -> "prefix"
  DivisionFormOperator -> "operator"

-- | A divisor or an exponent written in numeric literals alone.
data LiteralDivisor
  = -- | One literal, taken at the value it is written as, since GHC warns
    -- where its type cannot hold that value.
    LiteralDivisorSingle !DivisorLiteral
  | -- | Literals multiplied together.
    LiteralDivisorProduct !LiteralProduct
  deriving stock (Show, Eq, Generic)

instance Validity LiteralDivisor

-- [allow:TestPersistSpecPerPersistField] Its persistSpec is in
-- hopinion-gen's FactsSpec, which tests the facts of hopinion-rules as well as
-- hopinion.
-- The rule looks for one in a package called hopinion-rules-gen instead.
instance PersistField LiteralDivisor where
  toPersistValue = toPersistValue . literalDivisorText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a literal divisor") Right (parseLiteralDivisor t)

instance PersistFieldSql LiteralDivisor where
  sqlType _ = SqlString

literalDivisorText :: LiteralDivisor -> Text
literalDivisorText = \case
  LiteralDivisorSingle literal -> divisorLiteralText literal
  LiteralDivisorProduct p -> literalProductText p

parseLiteralDivisor :: Text -> Maybe LiteralDivisor
parseLiteralDivisor t = case parseLiteralProduct t of
  Just p -> Just (LiteralDivisorProduct p)
  Nothing -> LiteralDivisorSingle <$> lookup t [(divisorLiteralText l, l) | l <- [minBound .. maxBound]]

-- | Numeric literals multiplied together, as far as what their product would
-- do as a divisor depends on.
data LiteralProduct
  = -- | Integer literals, at their exact product.
    -- The value, rather than what it would do, because a product wraps at a
    -- bounded type without a warning, so what it is depends on the type.
    LiteralProductIntegral !Integer
  | -- | At least one of them fractional, at the sign of the product.
    -- Only the sign, because a fractional literal can be too large to compute,
    -- and at a type that neither wraps nor rounds a product is 0 exactly where
    -- a factor is.
    LiteralProductFractional !Ordering
  deriving stock (Show, Eq, Generic)

instance Validity LiteralProduct

-- [allow:TestPersistSpecPerPersistField] Its persistSpec is in
-- hopinion-gen's FactsSpec, which tests the facts of hopinion-rules as well as
-- hopinion.
-- The rule looks for one in a package called hopinion-rules-gen instead.
instance PersistField LiteralProduct where
  toPersistValue = toPersistValue . literalProductText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a literal product") Right (parseLiteralProduct t)

instance PersistFieldSql LiteralProduct where
  sqlType _ = SqlString

literalProductText :: LiteralProduct -> Text
literalProductText = \case
  LiteralProductIntegral n -> T.pack (unwords ["product", show @Integer n])
  LiteralProductFractional sign -> T.pack (unwords ["fractional-product", signText sign])

parseLiteralProduct :: Text -> Maybe LiteralProduct
parseLiteralProduct t = case (T.stripPrefix "product " t, T.stripPrefix "fractional-product " t) of
  (Just n, _) -> case T.signed T.decimal n of
    Right (value, "") -> Just (LiteralProductIntegral value)
    Right _ -> Nothing
    Left _ -> Nothing
  (Nothing, Just sign) -> LiteralProductFractional <$> lookup (T.unpack sign) [(signText s, s) | s <- [minBound .. maxBound]]
  (Nothing, Nothing) -> Nothing

-- | The product of two products: exact while both are of integers, and its
-- sign once one is fractional.
multiplied :: LiteralProduct -> LiteralProduct -> LiteralProduct
multiplied a b = case (a, b) of
  (LiteralProductIntegral m, LiteralProductIntegral n) -> LiteralProductIntegral (m * n)
  (LiteralProductIntegral m, LiteralProductFractional sign) -> LiteralProductFractional (signTimes (compare m 0) sign)
  (LiteralProductFractional sign, LiteralProductIntegral n) -> LiteralProductFractional (signTimes sign (compare n 0))
  (LiteralProductFractional s, LiteralProductFractional t) -> LiteralProductFractional (signTimes s t)

signTimes :: Ordering -> Ordering -> Ordering
signTimes s t = case (s, t) of
  (EQ, _) -> EQ
  (_, EQ) -> EQ
  (LT, LT) -> GT
  (LT, GT) -> LT
  (GT, LT) -> LT
  (GT, GT) -> GT

negated :: LiteralProduct -> LiteralProduct
negated = \case
  LiteralProductIntegral n -> LiteralProductIntegral (negate n)
  LiteralProductFractional sign -> LiteralProductFractional (compare EQ sign)

-- | A binding of a name with no arguments, no guards and one equation, whose
-- right-hand side is numeric literals and variables multiplied together, which
-- a divisor can be the name of.
data DivisorBinding = DivisorBinding
  { divisorBindingName :: !Text,
    -- | The name where it is bound, which is how the compiler tells a local
    -- binding apart from every other.
    divisorBindingSpan :: !Span,
    divisorBindingScope :: !BindingScope,
    divisorBindingLiterals :: !LiteralProduct,
    -- | Each variable it multiplies by, which only the compiler can say the
    -- binding of.
    divisorBindingVariables :: ![Span]
  }

-- | Whether a binding is one of its module's declarations, which another
-- module can refer to by name, or a local one, which only its own module can
-- refer to, by where it is bound.
data BindingScope
  = BindingScopeTopLevel
  | BindingScopeLocal
  deriving stock (Show, Eq, Enum, Bounded, Generic)

instance Validity BindingScope

-- [allow:TestPersistSpecPerPersistField] Its persistSpec is in
-- hopinion-gen's FactsSpec, which tests the facts of hopinion-rules as well as
-- hopinion.
-- The rule looks for one in a package called hopinion-rules-gen instead.
instance PersistField BindingScope where
  toPersistValue = toPersistValue . bindingScopeText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a binding scope") Right (lookup t [(bindingScopeText s, s) | s <- [minBound .. maxBound]])

instance PersistFieldSql BindingScope where
  sqlType _ = SqlString

bindingScopeText :: BindingScope -> Text
bindingScopeText = \case
  BindingScopeTopLevel -> "top-level"
  BindingScopeLocal -> "local"

signText :: Ordering -> String
signText = \case
  LT -> "negative"
  EQ -> "zero"
  GT -> "positive"

-- | What a fractional literal of this sign would do as a divisor.
fractionalDivisorLiteral :: Ordering -> DivisorLiteral
fractionalDivisorLiteral = \case
  EQ -> DivisorLiteralZero
  GT -> DivisorLiteralPositive
  LT -> DivisorLiteralNegative

-- | What a numeric literal would do as a divisor or an exponent.
--
-- Only these answers, rather than the value, because the value of a
-- fractional literal can be too large to compute, and only these tell whether
-- a function accepts it.
data DivisorLiteral
  = DivisorLiteralZero
  | -- | An integer literal of -1, which overflows integer division at the
    -- least value of a bounded signed type.
    DivisorLiteralMinusOne
  | -- | Any other negative literal, a fractional one of -1 included, since a
    -- fractional literal is never the divisor of integer division.
    DivisorLiteralNegative
  | DivisorLiteralPositive
  deriving stock (Show, Eq, Enum, Bounded, Generic)

instance Validity DivisorLiteral

divisorLiteralText :: DivisorLiteral -> Text
divisorLiteralText = \case
  DivisorLiteralZero -> "zero"
  DivisorLiteralMinusOne -> "minus-one"
  DivisorLiteralNegative -> "negative"
  DivisorLiteralPositive -> "positive"

-- | What an integer literal of this value would do as a divisor or an
-- exponent.
integerDivisorLiteral :: Integer -> DivisorLiteral
integerDivisorLiteral n = case compare n 0 of
  EQ -> DivisorLiteralZero
  GT -> DivisorLiteralPositive
  LT -> if n == -1 then DivisorLiteralMinusOne else DivisorLiteralNegative

-- | One of base's functions that throw on some divisor, or, for @^@, on some
-- exponent.
data DivisionFunction
  = DivisionFunctionInteger !IntegerDivision
  | DivisionFunctionNonzero !NonzeroDivision
  | DivisionFunctionPower

-- | One of base's integer divisions, which throw on 0 and overflow at the
-- least value of a bounded signed type divided by -1.
data IntegerDivision
  = IntegerDivisionDiv
  | IntegerDivisionMod
  | IntegerDivisionQuot
  | IntegerDivisionRem
  | IntegerDivisionDivMod
  | IntegerDivisionQuotRem
  deriving stock (Enum, Bounded)

-- | One of base's divisions that throw on 0 alone.
data NonzeroDivision
  = NonzeroDivisionRatio
  | NonzeroDivisionDivide
  | NonzeroDivisionRecip
  | NonzeroDivisionFixedDiv
  | NonzeroDivisionFixedMod
  | NonzeroDivisionFixedDivMod
  deriving stock (Enum, Bounded)

divisionFunctions :: [DivisionFunction]
divisionFunctions =
  concat
    [ map DivisionFunctionInteger [minBound .. maxBound],
      map DivisionFunctionNonzero [minBound .. maxBound],
      [DivisionFunctionPower]
    ]

-- | The name base gives the function, which is also how a use is spelled.
divisionFunctionName :: DivisionFunction -> Text
divisionFunctionName = \case
  DivisionFunctionInteger division -> case division of
    IntegerDivisionDiv -> "div"
    IntegerDivisionMod -> "mod"
    IntegerDivisionQuot -> "quot"
    IntegerDivisionRem -> "rem"
    IntegerDivisionDivMod -> "divMod"
    IntegerDivisionQuotRem -> "quotRem"
  DivisionFunctionNonzero division -> case division of
    NonzeroDivisionRatio -> "%"
    NonzeroDivisionDivide -> "/"
    NonzeroDivisionRecip -> "recip"
    NonzeroDivisionFixedDiv -> "div'"
    NonzeroDivisionFixedMod -> "mod'"
    NonzeroDivisionFixedDivMod -> "divMod'"
  DivisionFunctionPower -> "^"

divisionFunctionNamed :: Text -> Maybe DivisionFunction
divisionFunctionNamed name = lookup name [(divisionFunctionName f, f) | f <- divisionFunctions]
