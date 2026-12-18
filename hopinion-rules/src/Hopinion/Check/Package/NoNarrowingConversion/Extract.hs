-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks where a numeric conversion is used.
module Hopinion.Check.Package.NoNarrowingConversion.Extract
  ( conversionsOf,
    namedConversionsOf,
  )
where

import Data.Maybe (isJust)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Package.NoNarrowingConversion.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Facts.Place

-- | Every use of one of the conversion functions, by name, applied or not.
--
-- By name here, and by what the name resolves to once the compiler has said,
-- since a module can define a function by one of these names itself.
conversionsOf :: ModuleContext -> [LHsExpr GhcPs] -> [Conversion]
conversionsOf ctx exprs =
  let rp = moduleContextPath ctx
   in [ Conversion
          { conversionFunction = function,
            conversionSpan = sp,
            conversionDecl = case scopeOf ctx sp of
              ScopeKeyOfDecl _ d -> Just d
              ScopeKeyOfFile _ -> Nothing
              ScopeKeyOfImport _ _ -> Nothing
          }
      | e <- exprs,
        let sp = spanOfSrcSpan rp (getLocA e),
        HsVar _ n <- [unLoc e],
        Just function <- [conversionFunctionNamed (rdrText (unLoc n))]
      ]

-- | Every definition whose one equation is a conversion function and nothing
-- else, wherever it is written: a where clause and a let define one the same
-- way a top-level function does.
namedConversionsOf :: ModuleContext -> [HsBind GhcPs] -> [NamedConversion]
namedConversionsOf ctx binds =
  let rp = moduleContextPath ctx
   in [ NamedConversion
          { namedConversionSpan = spanOfSrcSpan rp (getLocA conversion),
            namedConversionBinder = spanOfSrcSpan rp (getLocA name)
          }
      | FunBind {fun_id = name, fun_matches = mg} <- binds,
        [equation] <- [unLoc (mg_alts mg)],
        Just conversion <- [wholeConversion (unLoc equation)]
      ]

-- | The conversion function an equation is, when it has no guards and no
-- where clause, and takes no argument or passes its one argument straight to
-- the conversion.
wholeConversion :: Match GhcPs (LHsExpr GhcPs) -> Maybe (LHsExpr GhcPs)
wholeConversion m = case (unLoc (m_pats m), m_grhss m) of
  (pats, GRHSs {grhssGRHSs = [rhs], grhssLocalBinds = EmptyLocalBinds _}) -> case unLoc rhs of
    GRHS _ [] body -> case map unLoc pats of
      [] -> conversionIn body
      [VarPat _ argument] -> case unLoc (peelExpr body) of
        HsApp _ function applied
          | isVariable (rdrText (unLoc argument)) applied -> conversionIn function
        _ -> Nothing
      _ -> Nothing
    GRHS {} -> Nothing
  _ -> Nothing

-- | The name of the conversion function this expression is, with any
-- parentheses or type application around it.
conversionIn :: LHsExpr GhcPs -> Maybe (LHsExpr GhcPs)
conversionIn le =
  let peeled = peelExpr le
   in case unLoc peeled of
        HsAppType _ f _ -> conversionIn f
        HsVar _ n | isJust (conversionFunctionNamed (rdrText (unLoc n))) -> Just peeled
        _ -> Nothing
