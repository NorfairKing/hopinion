{-# LANGUAGE LambdaCase #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks what a literal would do as a divisor.
module Hopinion.Check.Package.NoPartialDivision.Extract
  ( divisionSitesOf,
    divisorLiteralsOf,
  )
where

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

-- | Where every numeric literal is written, with what it would do as a
-- divisor or an exponent.
--
-- Every literal rather than the divisors, because which expression is a
-- divisor is only known once the compiler has grouped the operators.
-- A literal in parentheses, with a type signature or negated is one too, and
-- each of those is written at its own span.
divisorLiteralsOf :: ModuleContext -> [LHsExpr GhcPs] -> [(Span, DivisorLiteral)]
divisorLiteralsOf ctx exprs =
  [ (spanOfSrcSpan (moduleContextPath ctx) (getLocA le), divisorLiteralOf v)
  | le <- exprs,
    Just v <- [numericLiteral le]
  ]

-- | A numeric literal, as far as what it would do as a divisor depends on.
--
-- Only the sign of a fractional one, because its value is its significand
-- times a power that can be too large to compute.
data NumericLiteral
  = NumericLiteralIntegral !Integer
  | NumericLiteralFractional !Ordering

divisorLiteralOf :: NumericLiteral -> DivisorLiteral
divisorLiteralOf = \case
  NumericLiteralIntegral n -> case compare n 0 of
    EQ -> DivisorLiteralZero
    GT -> DivisorLiteralPositive
    LT -> if n == -1 then DivisorLiteralMinusOne else DivisorLiteralNegative
  NumericLiteralFractional sign -> case sign of
    EQ -> DivisorLiteralZero
    GT -> DivisorLiteralPositive
    LT -> DivisorLiteralNegative

-- | A numeric literal, negated or not, under any parentheses or type
-- signatures.
numericLiteral :: LHsExpr GhcPs -> Maybe NumericLiteral
numericLiteral le = case unLoc (peelExpr le) of
  HsOverLit _ OverLit {ol_val = HsIntegral il} -> Just (NumericLiteralIntegral (il_value il))
  HsOverLit _ OverLit {ol_val = HsFractional fl} -> Just (NumericLiteralFractional (compare (fl_signi fl) 0))
  NegApp _ e _ ->
    numericLiteral e >>= \case
      NumericLiteralIntegral n -> Just (NumericLiteralIntegral (negate n))
      NumericLiteralFractional sign -> Just (NumericLiteralFractional (compare EQ sign))
  _ -> Nothing
