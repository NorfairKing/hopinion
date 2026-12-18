{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks what a literal would do as a divisor.
module Hopinion.Check.Package.NoPartialDivision.Extract
  ( divisionSitesOf,
    divisorLiteralsOf,
    divisorBindingsOf,
  )
where

import Data.Set (Set)
import qualified Data.Set as S
import GHC.Hs
import GHC.Types.SourceText (FractionalLit (..), IntegralLit (..))
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import Hopinion.Check.Package.NoPartialDivision.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Facts.Place
import Hopinion.Parse (ParsedModule, parsedModuleDecls)
import Path (File, Path, Rel)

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
  let rp = moduleContextPath ctx
   in [ (spanOfSrcSpan rp (getLocA le), divisor)
      | le <- exprs,
        Just divisor <- [literalDivisorOf rp le]
      ]

literalDivisorOf :: Path Rel File -> LHsExpr GhcPs -> Maybe LiteralDivisor
literalDivisorOf rp le = case numericLiteral le of
  Just v -> Just (LiteralDivisorSingle (divisorLiteralOf v))
  Nothing -> do
    factors <- factorsOf rp le
    if null (factorsVariables factors)
      then Just (LiteralDivisorProduct (factorsLiterals factors))
      else Nothing

-- | Every binding a divisor can be the name of and the rule can know the value
-- of, once the compiler has said what the variables in it refer to.
--
-- Only a binding of a name, since a pattern binding's value is a part of its
-- right-hand side, and with no arguments, guards or second equation, since
-- each of those makes its value depend on something other than its
-- right-hand side.
divisorBindingsOf :: ModuleContext -> ParsedModule -> [HsBind GhcPs] -> [DivisorBinding]
divisorBindingsOf ctx parsed binds =
  let rp = moduleContextPath ctx
      topLevel :: Set Span
      topLevel =
        S.fromList
          [ spanOfSrcSpan rp (getLocA (fun_id b))
          | L _ (ValD _ b@FunBind {}) <- parsedModuleDecls parsed
          ]
   in [ DivisorBinding
          { divisorBindingName = rdrText (unLoc name),
            divisorBindingSpan = sp,
            divisorBindingScope =
              if S.member sp topLevel
                then BindingScopeTopLevel
                else BindingScopeLocal,
            divisorBindingLiterals = factorsLiterals factors,
            divisorBindingVariables = factorsVariables factors
          }
      | FunBind {fun_id = name, fun_matches = mg} <- binds,
        let sp = spanOfSrcSpan rp (getLocA name),
        [L _ Match {m_pats = L _ [], m_grhss = GRHSs {grhssGRHSs = [L _ (GRHS _ [] body)]}}] <- [unLoc (mg_alts mg)],
        Just factors <- [factorsOf rp body]
      ]

-- | Numeric literals and variables multiplied together: the product of the
-- literals, and where each variable is written.
data Factors = Factors
  { factorsLiterals :: !LiteralProduct,
    factorsVariables :: ![Span]
  }

-- | Numeric literals and variables multiplied with @*@, negated or not, under
-- any parentheses or type signatures.
--
-- Every factor multiplied, in whichever order the parser grouped them, since
-- the parser has no fixities and the product is the same in any grouping.
-- A @*@ is taken to be 'Num''s, as a literal is taken to be 'fromInteger''s.
factorsOf :: Path Rel File -> LHsExpr GhcPs -> Maybe Factors
factorsOf rp le =
  let peeled = peelExpr le
   in case numericLiteral peeled of
        Just v ->
          Just
            Factors
              { factorsLiterals = v,
                factorsVariables = []
              }
        Nothing -> case unLoc peeled of
          HsVar _ _ ->
            Just
              Factors
                { factorsLiterals = LiteralProductIntegral 1,
                  factorsVariables = [spanOfSrcSpan rp (getLocA peeled)]
                }
          OpApp _ l op r
            | isVariable "*" op -> timesFactors <$> factorsOf rp l <*> factorsOf rp r
          NegApp _ e _ -> negatedFactors <$> factorsOf rp e
          _ -> Nothing

timesFactors :: Factors -> Factors -> Factors
timesFactors a b =
  Factors
    { factorsLiterals = multiplied (factorsLiterals a) (factorsLiterals b),
      factorsVariables = factorsVariables a ++ factorsVariables b
    }

-- | Negated factors, as their literals negated, since @negate x@ is @-1 * x@
-- at every type the rule judges a product at.
negatedFactors :: Factors -> Factors
negatedFactors f =
  Factors
    { factorsLiterals = negated (factorsLiterals f),
      factorsVariables = factorsVariables f
    }

divisorLiteralOf :: LiteralProduct -> DivisorLiteral
divisorLiteralOf = \case
  LiteralProductIntegral n -> integerDivisorLiteral n
  LiteralProductFractional sign -> fractionalDivisorLiteral sign

-- | A numeric literal, negated or not, under any parentheses or type
-- signatures.
--
-- Only the sign of a fractional one, because its value is its significand
-- times a power that can be too large to compute.
numericLiteral :: LHsExpr GhcPs -> Maybe LiteralProduct
numericLiteral le = case unLoc (peelExpr le) of
  HsOverLit _ OverLit {ol_val = HsIntegral il} -> Just (LiteralProductIntegral (il_value il))
  HsOverLit _ OverLit {ol_val = HsFractional fl} -> Just (LiteralProductFractional (compare (fl_signi fl) 0))
  NegApp _ e _ -> negated <$> numericLiteral e
  _ -> Nothing
