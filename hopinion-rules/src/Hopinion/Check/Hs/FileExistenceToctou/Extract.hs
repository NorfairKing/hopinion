{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks which branches an existence check decides.
module Hopinion.Check.Hs.FileExistenceToctou.Extract (existenceGuardsOf) where

import Data.Data (Data)
import Data.Generics (listify)
import Data.List (tails)
import Data.Text (Text)
import GHC.Hs
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (SrcSpan, unLoc)
import Hopinion.Check.Hs.FileExistenceToctou.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module

-- | Every existence check in the module whose answer a branch is taken on.
--
-- By name, because which function a name refers to takes the compiler, and
-- every library that offers these names means the same check by them.
existenceGuardsOf :: ModuleContext -> [LHsExpr GhcPs] -> [ExistenceGuard]
existenceGuardsOf ctx exprs =
  let rp = moduleContextPath ctx
   in [ ExistenceGuard
          { existenceGuardShape = shape,
            existenceGuardSpan = sp,
            existenceGuardScope = scopeOf ctx sp
          }
      | e <- exprs,
        (shape, at) <- boundThenBranched e ++ monadicConditional e,
        let sp = spanOfSrcSpan rp at
      ]

existenceChecks :: [Text]
existenceChecks = ["doesFileExist", "doesDirExist", "doesDirectoryExist", "doesPathExist"]

-- | Whether this expression runs an existence check and nothing else, lifted
-- or not.
isExistenceCheck :: LHsExpr GhcPs -> Bool
isExistenceCheck le = case unLoc (peelExpr le) of
  HsVar _ n -> rdrText (unLoc n) `elem` existenceChecks
  HsAppType _ f _ -> isExistenceCheck f
  HsApp _ f a
    | isFunction "liftIO" f -> isExistenceCheck a
    | otherwise -> isExistenceCheck f
  OpApp _ l op r
    | isVariable "$" op ->
        if isFunction "liftIO" l then isExistenceCheck r else isExistenceCheck l
  _ -> False

-- | A do block that binds the answer of an existence check and branches on it
-- in a later statement, found at the binding.
--
-- Within one block only, because that is where both halves of the pattern are
-- written next to each other, and following the answer anywhere else is
-- following data flow, which a parse tree does not have.
boundThenBranched :: LHsExpr GhcPs -> [(GuardShape, SrcSpan)]
boundThenBranched le = case unLoc le of
  HsDo _ _ lstmts ->
    [ (GuardShapeBoundThenBranched, getLocA lstmt)
    | lstmt : later <- tails (unLoc lstmts),
      BindStmt _ pat body <- [unLoc lstmt],
      isExistenceCheck body,
      Just name <- [patName pat],
      any (branchesOn name) later
    ]
  _ -> []

patName :: LPat GhcPs -> Maybe Text
patName lp = case unLoc lp of
  VarPat _ n -> Just (rdrText (unLoc n))
  ParPat _ p -> patName p
  BangPat _ p -> patName p
  _ -> Nothing

-- | Whether this statement decides what to do on this name.
branchesOn :: Text -> ExprLStmt GhcPs -> Bool
branchesOn name lstmt = case unLoc lstmt of
  BindStmt _ _ body -> any (mentions name) (conditionsOf body)
  BodyStmt _ body _ _ -> any (mentions name) (conditionsOf body)
  LastStmt _ body _ _ -> any (mentions name) (conditionsOf body)
  _ -> False

-- | What the expression a statement runs branches on, looking through @$@,
-- @pure@ and the arguments after a condition, so that
-- @pure (if exists then a else b)@ and @when exists act@ both answer.
conditionsOf :: LHsExpr GhcPs -> [LHsExpr GhcPs]
conditionsOf le = case unLoc (peelExpr le) of
  HsIf _ c _ _ -> [c]
  HsCase _ s _ -> [s]
  HsMultiIf _ lgrhss ->
    [ guardExpr
    | lgrhs <- lgrhss,
      GRHS _ guards _ <- [unLoc lgrhs],
      lguard <- guards,
      BodyStmt _ guardExpr _ _ <- [unLoc lguard]
    ]
  HsApp _ f a
    | isFunction "when" f || isFunction "unless" f -> [a]
    | isFunction "pure" f || isFunction "return" f -> conditionsOf a
    | otherwise -> conditionsOf f
  OpApp _ l op r
    | isVariable "$" op -> conditionsOf l ++ conditionsOf r
  _ -> []

-- | @whenM@, @unlessM@ or @ifM@ handed an existence check, found at the
-- application.
monadicConditional :: LHsExpr GhcPs -> [(GuardShape, SrcSpan)]
monadicConditional le = case unLoc le of
  HsApp _ f c
    | any (`isFunction` f) ["whenM", "unlessM", "ifM"],
      isExistenceCheck c ->
        [(GuardShapeMonadicConditional, getLocA le)]
  _ -> []

-- | Whether this name is written anywhere in there.
--
-- Every occurrence of the spelling rather than only the ones that resolve to
-- the binding, because deciding which is which is renaming.
mentions :: (Data a) => Text -> a -> Bool
mentions name x = any ((== name) . rdrText) (listify (const True :: RdrName -> Bool) x)
