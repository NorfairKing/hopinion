-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks where a numeric conversion is used.
module Hopinion.Check.Package.NoNarrowingConversion.Extract (conversionsOf) where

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
