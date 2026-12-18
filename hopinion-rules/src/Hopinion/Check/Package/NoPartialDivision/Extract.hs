{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks what a literal would do as a divisor.
module Hopinion.Check.Package.NoPartialDivision.Extract
  ( divisionSitesOf,
    divisorLiteralsOf,
  )
where

import Control.Applicative ((<|>))
import Data.Set (Set)
import qualified Data.Set as S
import GHC.Hs
import GHC.Types.SourceText (FractionalLit (..), IntegralLit (..))
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Package.NoPartialDivision.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Facts.Place

-- | Every use of a variable spelled like a partial division function, with
-- how it is written.
--
-- Every one, whatever its divisor looks like here: which code is its divisor
-- is the compiler's to say, since the parser has no fixities.
divisionSitesOf :: ModuleContext -> [LHsExpr GhcPs] -> [DivisionSite]
divisionSitesOf ctx exprs =
  let rp = moduleContextPath ctx
      operators :: Set Span
      operators =
        S.fromList
          [ spanOfSrcSpan rp (getLocA n)
          | le <- exprs,
            op <- case unLoc le of
              OpApp _ _ op _ -> [op]
              SectionL _ _ op -> [op]
              SectionR _ op _ -> [op]
              _ -> [],
            HsVar _ n <- [unLoc op]
          ]
   in [ DivisionSite
          { divisionSiteFunction = name,
            divisionSiteSpan = sp,
            divisionSiteForm =
              if S.member sp operators
                then DivisionFormOperator
                else DivisionFormPrefix,
            divisionSiteDecl = case scopeOf ctx sp of
              ScopeKeyOfDecl _ d -> Just d
              ScopeKeyOfFile _ -> Nothing
              ScopeKeyOfImport _ _ -> Nothing
          }
      | le <- exprs,
        HsVar _ n <- [unLoc le],
        let name = rdrText (unLoc n),
        name `elem` map divisionFunctionName divisionFunctions,
        let sp = spanOfSrcSpan rp (getLocA n)
      ]

-- | Where every divisor written in numeric literals alone is written, with
-- what it is.
--
-- Every one rather than the divisors, because which expression is a divisor
-- is only known once the compiler has grouped the operators.
-- One in parentheses, with a type signature or negated is one too, and each
-- of those is written at its own span.
divisorLiteralsOf :: ModuleContext -> [LHsExpr GhcPs] -> [(Span, LiteralDivisor)]
divisorLiteralsOf ctx exprs =
  [ (spanOfSrcSpan (moduleContextPath ctx) (getLocA le), divisor)
  | le <- exprs,
    Just divisor <- [literalDivisorOf le]
  ]

literalDivisorOf :: LHsExpr GhcPs -> Maybe LiteralDivisor
literalDivisorOf le = case numericLiteral le of
  Just v -> Just (LiteralDivisorSingle (divisorLiteralOf v))
  Nothing ->
    literalProduct le >>= \case
      NumericLiteralIntegral n -> Just (LiteralDivisorProduct n)
      NumericLiteralFractional sign -> Just (LiteralDivisorFractionalProduct sign)

-- | A numeric literal, as far as what it would do as a divisor depends on.
--
-- Only the sign of a fractional one, because its value is its significand
-- times a power that can be too large to compute.
data NumericLiteral
  = NumericLiteralIntegral !Integer
  | NumericLiteralFractional !Ordering

divisorLiteralOf :: NumericLiteral -> DivisorLiteral
divisorLiteralOf = \case
  NumericLiteralIntegral n -> integerDivisorLiteral n
  NumericLiteralFractional sign -> fractionalDivisorLiteral sign

-- | Numeric literals multiplied with @*@, negated or not, under any
-- parentheses or type signatures.
--
-- Every factor multiplied, in whichever order the parser grouped them, since
-- the parser has no fixities and the product is the same in any grouping.
-- A @*@ is taken to be 'Num''s, as a literal is taken to be 'fromInteger''s.
literalProduct :: LHsExpr GhcPs -> Maybe NumericLiteral
literalProduct le = case unLoc (peelExpr le) of
  OpApp _ l op r
    | isVariable "*" op -> multiplied <$> literalFactor l <*> literalFactor r
  NegApp _ e _ -> negated <$> literalProduct e
  _ -> Nothing

literalFactor :: LHsExpr GhcPs -> Maybe NumericLiteral
literalFactor le = numericLiteral le <|> literalProduct le

-- | The product of two factors: exact while both are integers, and its sign
-- once one is fractional.
multiplied :: NumericLiteral -> NumericLiteral -> NumericLiteral
multiplied a b = case (a, b) of
  (NumericLiteralIntegral m, NumericLiteralIntegral n) -> NumericLiteralIntegral (m * n)
  (NumericLiteralIntegral m, NumericLiteralFractional sign) -> NumericLiteralFractional (signTimes (compare m 0) sign)
  (NumericLiteralFractional sign, NumericLiteralIntegral n) -> NumericLiteralFractional (signTimes sign (compare n 0))
  (NumericLiteralFractional s, NumericLiteralFractional t) -> NumericLiteralFractional (signTimes s t)

signTimes :: Ordering -> Ordering -> Ordering
signTimes s t = case (s, t) of
  (EQ, _) -> EQ
  (_, EQ) -> EQ
  (LT, LT) -> GT
  (LT, GT) -> LT
  (GT, LT) -> LT
  (GT, GT) -> GT

negated :: NumericLiteral -> NumericLiteral
negated = \case
  NumericLiteralIntegral n -> NumericLiteralIntegral (negate n)
  NumericLiteralFractional sign -> NumericLiteralFractional (compare EQ sign)

-- | A numeric literal, negated or not, under any parentheses or type
-- signatures.
numericLiteral :: LHsExpr GhcPs -> Maybe NumericLiteral
numericLiteral le = case unLoc (peelExpr le) of
  HsOverLit _ OverLit {ol_val = HsIntegral il} -> Just (NumericLiteralIntegral (il_value il))
  HsOverLit _ OverLit {ol_val = HsFractional fl} -> Just (NumericLiteralFractional (compare (fl_signi fl) 0))
  NegApp _ e _ -> negated <$> numericLiteral e
  _ -> Nothing
