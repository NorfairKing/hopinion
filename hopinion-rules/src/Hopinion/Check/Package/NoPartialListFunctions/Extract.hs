-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks which names are spelled like a partial function.
module Hopinion.Check.Package.NoPartialListFunctions.Extract (candidatesOf) where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Package.NoPartialListFunctions.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Facts.Place

-- | Every use of a variable spelled like one of these names, qualified or not.
--
-- A use is a variable in an expression, which covers an operator written
-- infix, a section, and a function written between backticks: each of those
-- holds the name as a variable.
candidatesOf :: Set Text -> ModuleContext -> [HsExpr GhcPs] -> [Candidate]
candidatesOf names ctx exprs =
  [ Candidate
      { candidateName = name,
        candidateSpan = sp,
        candidateDecl = case scopeOf ctx sp of
          ScopeKeyOfDecl _ d -> Just d
          ScopeKeyOfFile _ -> Nothing
          ScopeKeyOfImport _ _ -> Nothing
      }
  | HsVar _ ln <- exprs,
    let name = rdrText (unLoc ln),
    S.member name names,
    let sp = spanOfSrcSpan (moduleContextPath ctx) (getLocA ln)
  ]
