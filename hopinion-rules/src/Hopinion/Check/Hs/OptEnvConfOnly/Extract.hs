module Hopinion.Check.Hs.OptEnvConfOnly.Extract
  ( variablesNamedOf,
    importsOf,
  )
where

import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Hs.OptEnvConfOnly.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule (..))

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
        variableFactScope = declScopeOf (moduleContextRef ctx) (moduleContextDecls ctx) sp
      }
  | le <- exprs,
    HsVar _ n <- [unLoc le],
    let name = rdrText (unLoc n),
    name `elem` names,
    let sp = spanOfSrcSpan (moduleContextPath ctx) (getLocA le)
  ]

importsOf :: ModuleContext -> ParsedModule -> [ImportFact]
importsOf ctx parsed =
  [ ImportFact
      { importFactModule = importedModuleOf limport,
        importFactSpan = sp,
        importFactScope = declScopeOf (moduleContextRef ctx) (moduleContextDecls ctx) sp
      }
  | limport <- hsmodImports (unLoc (parsedModuleAst parsed)),
    let sp = importedModuleSpanOf (moduleContextPath ctx) limport
  ]
