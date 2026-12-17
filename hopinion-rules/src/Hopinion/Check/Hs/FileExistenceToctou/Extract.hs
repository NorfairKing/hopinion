{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks where a path's existence is checked.
module Hopinion.Check.Hs.FileExistenceToctou.Extract (existenceChecksOf) where

import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Hs.FileExistenceToctou.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module

-- | Every use of an existence check in the module.
--
-- Every use rather than only those whose answer is branched on, because the
-- answer can reach the action that touches the path any number of ways, such
-- as a filter, a guard or a helper, and following it there is following data
-- flow, which a parse tree does not have.
-- A use that is right is rare enough to be worth the suppression that says
-- why.
--
-- By name, because which function a name refers to takes the compiler, and
-- every library that offers these names means the same check by them.
existenceChecksOf :: ModuleContext -> [LHsExpr GhcPs] -> [ExistenceCheck]
existenceChecksOf ctx exprs =
  let rp = moduleContextPath ctx
   in [ ExistenceCheck
          { existenceCheckSpan = sp,
            existenceCheckScope = scopeOf ctx sp
          }
      | e <- exprs,
        isExistenceCheck e,
        let sp = spanOfSrcSpan rp (getLocA e)
      ]

-- | Whether this node is the variable itself, rather than something around
-- it, so that each use is found once.
isExistenceCheck :: LHsExpr GhcPs -> Bool
isExistenceCheck le = case unLoc le of
  HsVar _ n -> rdrText (unLoc n) `elem` existenceChecks
  _ -> False

existenceChecks :: [Text]
existenceChecks = ["doesFileExist", "doesDirExist", "doesDirectoryExist", "doesPathExist"]
