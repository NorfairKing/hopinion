{-# LANGUAGE LambdaCase #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks which uses of a function carry a type application.
module Hopinion.Check.Hs.ShowTypeApplication.Extract (untypedShowsOf) where

import Data.Generics (listify)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import qualified GHC.Types.SrcLoc as SrcLoc
import Hopinion.Check.Hs.ShowTypeApplication.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module

-- | Every use of one of these functions that no type application pins down.
--
-- A use is the variable rather than an application around it, so that each use
-- is found once.
-- A type application is a node around the function it applies to, so a
-- variable carries one when it is, parentheses and type signatures aside, the
-- function of one.
--
-- By name, because which function a name refers to takes the compiler, and a
-- function of a project's own that shares a name with one of these is rare
-- enough to suppress where it happens.
untypedShowsOf :: NonEmpty Text -> ModuleContext -> [LHsExpr GhcPs] -> [UntypedShow]
untypedShowsOf functions ctx exprs =
  let pinned :: [SrcLoc.SrcSpan]
      pinned = [getLocA (peelExpr f) | le <- exprs, Just f <- [pinnedFunctionOf le]]
   in [ UntypedShow
          { untypedShowFunction = name,
            untypedShowSpan = sp,
            untypedShowScope = scopeOf ctx sp
          }
      | le <- exprs,
        HsVar _ n <- [unLoc le],
        let name = rdrText (unLoc n),
        name `elem` functions,
        getLocA le `notElem` pinned,
        let sp = spanOfSrcSpan (moduleContextPath ctx) (getLocA le)
      ]

-- | The function a type application is applied to, when that application
-- names a type.
--
-- A wildcard anywhere in it leaves that much of the type to inference, which
-- is what the application was there to stop: @show \@[_]@ pins down no more
-- than @show@ does that it is shown as a list.
pinnedFunctionOf :: LHsExpr GhcPs -> Maybe (LHsExpr GhcPs)
pinnedFunctionOf le = case unLoc le of
  HsAppType _ f ty
    | null (listify isWildcard (hswc_body ty)) -> Just f
  _ -> Nothing

isWildcard :: HsType GhcPs -> Bool
isWildcard = \case
  HsWildCardTy _ -> True
  _ -> False
