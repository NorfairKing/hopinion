module Hopinion.Check.Hs.OptEnvConfOnly.Extract
  ( variablesNamedOf,
  )
where

import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Hs.OptEnvConfOnly.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module

-- | Every use of a variable with one of these names.
--
-- Only these names rather than every variable, because placing a fact in its
-- declaration is a search through the module's declarations, and a module
-- uses far more variables than it reads settings with.
variablesNamedOf :: [Text] -> ModuleContext -> [LHsExpr GhcPs] -> [VariableFact]
variablesNamedOf names ctx exprs =
  [ VariableFact
      { variableFactName = name,
        variableFactSpan = sp,
        variableFactScope = scopeOf ctx sp
      }
  | le <- exprs,
    HsVar _ n <- [unLoc le],
    let name = rdrText (unLoc n),
    name `elem` names,
    let sp = spanOfSrcSpan (moduleContextPath ctx) (getLocA le)
  ]
