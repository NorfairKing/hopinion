{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks what an instance method is defined as.
module Hopinion.Check.Package.NoRestatedGenValidDefaults.Extract (restatedMethodsOf) where

import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Package.NoRestatedGenValidDefaults.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule, parsedModuleDecls)

-- | Every method of an instance of a class named GenValid that is defined as
-- the function that method uses by default.
--
-- The instance is found among the module's instance facts by its span, so that
-- what its class and type are has the one answer the shared extraction gives.
restatedMethodsOf :: ModuleContext -> ParsedModule -> [RestatedMethod]
restatedMethodsOf ctx parsed =
  let rp = moduleContextPath ctx
   in [ RestatedMethod
          { restatedMethodInstance = inst,
            restatedMethodName = method,
            restatedMethodSpan = spanOfSrcSpan rp (getLocA lbind)
          }
      | ldecl <- parsedModuleDecls parsed,
        InstD _ (ClsInstD _ ci) <- [unLoc ldecl],
        inst <- moduleContextInstances ctx,
        instanceFactSpan inst == spanOfLocated rp ldecl,
        instanceFactClass inst == "GenValid",
        lbind <- cid_binds ci,
        Just method <- [restatedMethod (unLoc lbind)]
      ]

-- | The method this binding defines, when it defines it as that method's
-- default.
--
-- Read off genvalidity-1.1, where both methods default to the structural
-- functions, which keep what their unchecked counterparts give only where
-- @isValid@ holds.
--
-- Validity's @validate@ is not here: every way of restating its default is
-- also a @validate@ that does not extend @genericValidate@, which the rule
-- asking for that shape reports.
restatedMethod :: HsBind GhcPs -> Maybe Text
restatedMethod = \case
  FunBind {fun_id = name, fun_matches = mg} ->
    let method = rdrText (unLoc name)
     in case (method, unLoc (mg_alts mg)) of
          ("genValid", [lm])
            | equationRestates restatesGenValid (unLoc lm) -> Just method
          ("shrinkValid", [lm])
            | equationRestates restatesShrinkValid (unLoc lm) -> Just method
          _ -> Nothing
  PatBind {} -> Nothing
  VarBind {} -> Nothing
  PatSynBind {} -> Nothing

-- | Whether an equation with no guards and no where clause has arguments and a
-- body that restate the default.
equationRestates ::
  ([LPat GhcPs] -> LHsExpr GhcPs -> Bool) ->
  Match GhcPs (LHsExpr GhcPs) ->
  Bool
equationRestates restatesDefault m = case m_grhss m of
  GRHSs {grhssGRHSs = [lgrhs], grhssLocalBinds = EmptyLocalBinds _} -> case unLoc lgrhs of
    GRHS _ [] body -> restatesDefault (unLoc (m_pats m)) body
    GRHS {} -> False
  _ -> False

restatesGenValid :: [LPat GhcPs] -> LHsExpr GhcPs -> Bool
restatesGenValid pats body = null pats && isGenValidDefault body

-- | @genValidStructurally@, or the unchecked generator it checks, checked the
-- same way, with @suchThat@ infix or not.
--
-- Checking what has already been checked the same way changes nothing, so
-- either checked further by @isValid@ is still the default.
isGenValidDefault :: LHsExpr GhcPs -> Bool
isGenValidDefault e =
  isFunction "genValidStructurally" e
    || case checkedByValidity e of
      Just gen ->
        isFunction "genValidStructurallyWithoutExtraChecking" gen
          || isGenValidDefault gen
      Nothing -> False

-- | The generator this expression keeps only the values of where @isValid@
-- holds, if that is what it is.
checkedByValidity :: LHsExpr GhcPs -> Maybe (LHsExpr GhcPs)
checkedByValidity e =
  let checkedIf :: Bool -> LHsExpr GhcPs -> LHsExpr GhcPs -> Maybe (LHsExpr GhcPs)
      checkedIf isSuchThat gen predicate =
        if isSuchThat && isFunction "isValid" predicate then Just gen else Nothing
   in case unLoc (peelExpr e) of
        OpApp _ gen op predicate -> checkedIf (isFunction "suchThat" op) gen predicate
        HsApp _ f predicate -> case unLoc (peelExpr f) of
          HsApp _ suchThat gen -> checkedIf (isFunction "suchThat" suchThat) gen predicate
          _ -> Nothing
        _ -> Nothing

-- | What @shrinkValid@ defaults to, point-free, as a lambda, or applied to the
-- one argument.
restatesShrinkValid :: [LPat GhcPs] -> LHsExpr GhcPs -> Bool
restatesShrinkValid pats body = case pats of
  [] ->
    isShrinkValidDefault (pointFreeStages body)
      || case unLoc (peelExpr body) of
        HsLam _ LamSingle mg -> case unLoc (mg_alts mg) of
          [lm] -> equationRestates restatesShrinkValidApplied (unLoc lm)
          _ -> False
        _ -> False
  _ -> restatesShrinkValidApplied pats body

restatesShrinkValidApplied :: [LPat GhcPs] -> LHsExpr GhcPs -> Bool
restatesShrinkValidApplied pats body = case map unLoc pats of
  [VarPat _ argument] ->
    maybe False isShrinkValidDefault (appliedStages (rdrText (unLoc argument)) body)
  _ -> False

-- | Whether these functions, composed in order, are what @shrinkValid@
-- defaults to: @shrinkValidStructurally@, or the unfiltered shrinker it
-- filters, filtered the same way.
--
-- Filtering what has already been filtered the same way changes nothing, so
-- either filtered further by @isValid@ is still the default.
isShrinkValidDefault :: [LHsExpr GhcPs] -> Bool
isShrinkValidDefault stages =
  let isFilterByValidity :: LHsExpr GhcPs -> Bool
      isFilterByValidity e = case unLoc (peelExpr e) of
        HsApp _ f predicate -> isFunction "filter" f && isFunction "isValid" predicate
        _ -> False
   in case span isFilterByValidity stages of
        (filters, [f]) ->
          isFunction "shrinkValidStructurally" f
            || ( not (null filters)
                   && isFunction "shrinkValidStructurallyWithoutExtraFiltering" f
               )
        _ -> False

-- | The functions a function is the composition of, outermost first.
--
-- Composition is associative, so how the operands are grouped does not
-- matter.
pointFreeStages :: LHsExpr GhcPs -> [LHsExpr GhcPs]
pointFreeStages le = case unLoc (peelExpr le) of
  OpApp _ l op r | isVariable "." op -> pointFreeStages l ++ pointFreeStages r
  _ -> [le]

-- | The functions that, applied outermost first to the variable of this name,
-- give this expression, if that is all it is.
--
-- The parser nests every infix application to the left whatever its fixity,
-- so the left of an outer @$@ can hold operators that the source applies after
-- it.
-- Then one of the stages is itself an infix application, which no default's
-- function is, so the misreading can miss a restatement but never invent one.
appliedStages :: Text -> LHsExpr GhcPs -> Maybe [LHsExpr GhcPs]
appliedStages argument le = case unLoc (peelExpr le) of
  _ | isVariable argument le -> Just []
  HsApp _ f x -> (pointFreeStages f ++) <$> appliedStages argument x
  OpApp _ f op x | isVariable "$" op -> (pointFreeStages f ++) <$> appliedStages argument x
  _ -> Nothing
