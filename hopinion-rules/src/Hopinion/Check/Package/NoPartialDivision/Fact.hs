{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Package.NoPartialDivision.Fact
  ( DivisionSite (..),
    DivisionForm (..),
    DivisorLiteral (..),
    DivisionFunction (..),
    divisionFunctionName,
    divisionFunctionNamed,
  )
where

import Data.Text (Text)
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

-- | What an integer literal would do as a divisor.
--
-- Only the three answers, rather than the value, because the value of a
-- literal has no bound and only these tell what to do about a division by it.
data DivisorLiteral
  = -- | Neither zero nor minus one, which is safe at base's integer types.
    DivisorLiteralSafe
  | -- | Zero, which throws.
    DivisorLiteralZero
  | -- | Minus one, which overflows at the least value of a bounded signed
    -- type.
    DivisorLiteralMinusOne
  deriving stock (Show, Eq, Enum, Bounded, Generic)

instance Validity DivisorLiteral

-- [allow:TestPersistSpecPerPersistField] Its persistSpec is in
-- hopinion-gen's FactsSpec, which tests the facts of hopinion-rules as well as
-- hopinion.
-- The rule looks for one in a package called hopinion-rules-gen instead.
instance PersistField DivisorLiteral where
  toPersistValue = toPersistValue . divisorLiteralText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a divisor literal") Right (lookup t [(divisorLiteralText l, l) | l <- [minBound .. maxBound]])

instance PersistFieldSql DivisorLiteral where
  sqlType _ = SqlString

divisorLiteralText :: DivisorLiteral -> Text
divisorLiteralText = \case
  DivisorLiteralSafe -> "safe"
  DivisorLiteralZero -> "zero"
  DivisorLiteralMinusOne -> "minus-one"

-- | One of base's partial division functions.
data DivisionFunction
  = DivisionFunctionDiv
  | DivisionFunctionMod
  | DivisionFunctionQuot
  | DivisionFunctionRem
  | DivisionFunctionDivMod
  | DivisionFunctionQuotRem
  deriving stock (Enum, Bounded)

-- | The name base gives the function, which is also how a use is spelled.
divisionFunctionName :: DivisionFunction -> Text
divisionFunctionName = \case
  DivisionFunctionDiv -> "div"
  DivisionFunctionMod -> "mod"
  DivisionFunctionQuot -> "quot"
  DivisionFunctionRem -> "rem"
  DivisionFunctionDivMod -> "divMod"
  DivisionFunctionQuotRem -> "quotRem"

divisionFunctionNamed :: Text -> Maybe DivisionFunction
divisionFunctionNamed name = lookup name [(divisionFunctionName f, f) | f <- [minBound .. maxBound]]
