module Hopinion.Check.Project.SydtestOnly.Extract (importsOf) where

import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Project.SydtestOnly.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule (..))

importsOf :: ModuleContext -> ParsedModule -> [ImportFact]
importsOf ctx parsed =
  [ ImportFact
      { importFactModule = importedModuleOf limport,
        importFactSpan = importedModuleSpanOf (moduleContextPath ctx) limport
      }
  | limport <- hsmodImports (unLoc (parsedModuleAst parsed))
  ]
