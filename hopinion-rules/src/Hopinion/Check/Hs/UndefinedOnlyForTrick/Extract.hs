{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks whether a binding is the undefined trick. What is shared is how an
-- expression is taken apart, and that comes from 'Hopinion.Extract.Ghc'.
module Hopinion.Check.Hs.UndefinedOnlyForTrick.Extract (strayUndefinedsOf) where

import Data.Maybe (mapMaybe)
import qualified GHC.Data.EnumSet as EnumSet
import GHC.Hs
import qualified GHC.LanguageExtensions as LangExt
import GHC.Types.SrcLoc (SrcSpan, unLoc)
import Hopinion.Check.Hs.UndefinedOnlyForTrick.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule (..))

-- | Every @undefined@ in the module that is not the whole right-hand side of
-- the undefined trick.
--
-- By spelling rather than by what the name resolves to, which needs nothing
-- but the parse tree.
-- What that costs is an @undefined@ imported under another name, which goes
-- unnoticed, and a local definition called @undefined@, which is flagged.
strayUndefinedsOf :: ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> [StrayUndefined]
strayUndefinedsOf ctx parsed exprs =
  let rp = moduleContextPath ctx
      strictness = letStrictnessIn parsed
      tricks :: [SrcSpan]
      tricks = concatMap (trickRightHandSides strictness) exprs
   in [ StrayUndefined
          { strayUndefinedSpan = sp,
            strayUndefinedScope = scopeOf ctx sp
          }
      | le <- exprs,
        isUndefined le,
        getLocA le `notElem` tricks,
        let sp = spanOfSrcSpan rp (getLocA le)
      ]

-- | Whether an unmarked let binding is evaluated when the let is.
data LetStrictness
  = LetStrictnessLazy
  | LetStrictnessStrict

letStrictnessIn :: ParsedModule -> LetStrictness
letStrictnessIn parsed =
  if EnumSet.member LangExt.Strict (parsedModuleExtensions parsed)
    then LetStrictnessStrict
    else LetStrictnessLazy

-- | Without peeling, because the walk hands over the parentheses and the
-- variable inside them as two nodes, and only one of them is the use.
isUndefined :: LHsExpr GhcPs -> Bool
isUndefined le = case unLoc le of
  HsVar _ n -> rdrText (unLoc n) == "undefined"
  _ -> False

-- | Where the @undefined@ of each undefined trick this expression binds is.
--
-- A @let@ expression and a @let@ statement of a do-block, and nothing else:
-- a @where@ clause is not where the trick goes, and a @let@ in a guard or a
-- comprehension is not where anybody writes it.
trickRightHandSides :: LetStrictness -> LHsExpr GhcPs -> [SrcSpan]
trickRightHandSides strictness le = case unLoc le of
  HsLet _ binds _ -> trickRightHandSidesIn strictness binds
  HsDo _ flavour stmts -> case flavour of
    DoExpr _ -> concatMap (letStatementTricks strictness . unLoc) (unLoc stmts)
    MDoExpr _ -> concatMap (letStatementTricks strictness . unLoc) (unLoc stmts)
    GhciStmtCtxt -> []
    ListComp -> []
    MonadComp -> []
  _ -> []

-- | The tricks a statement of a do-block binds, including those in a @rec@
-- block, which is a list of statements of the same do-block.
letStatementTricks :: LetStrictness -> ExprStmt GhcPs -> [SrcSpan]
letStatementTricks strictness = \case
  LetStmt _ binds -> trickRightHandSidesIn strictness binds
  RecStmt {recS_stmts = stmts} -> concatMap (letStatementTricks strictness . unLoc) (unLoc stmts)
  _ -> []

trickRightHandSidesIn :: LetStrictness -> HsLocalBinds GhcPs -> [SrcSpan]
trickRightHandSidesIn strictness = \case
  HsValBinds _ (ValBinds _ binds _) -> mapMaybe (trickRightHandSide strictness . unLoc) binds
  _ -> []

-- | Where the @undefined@ is, when this binding is the undefined trick: a
-- constructor applied to nothing but wildcards, bound to @undefined@ and
-- nothing else, in a binding that is never evaluated.
--
-- A guard or a @where@ clause on the binding is something other than the
-- trick.
-- A binding is never evaluated when it is lazy, which an unmarked one is
-- unless @Strict@ is on, and a @~@ one is either way.
-- So the @~@ is asked for under @Strict@, and refused elsewhere, where it says
-- nothing.
trickRightHandSide :: LetStrictness -> HsBind GhcPs -> Maybe SrcSpan
trickRightHandSide strictness = \case
  PatBind {pat_lhs = lhs, pat_rhs = rhs}
    | isNeverEvaluatedTrickPattern strictness (unLoc lhs),
      GRHSs {grhssGRHSs = [lgrhs], grhssLocalBinds = EmptyLocalBinds _} <- rhs,
      GRHS _ [] body <- unLoc lgrhs,
      isVariable "undefined" body ->
        Just (getLocA (peelExpr body))
  _ -> Nothing

isNeverEvaluatedTrickPattern :: LetStrictness -> Pat GhcPs -> Bool
isNeverEvaluatedTrickPattern strictness pat = case (strictness, pat) of
  (_, ParPat _ p) -> isNeverEvaluatedTrickPattern strictness (unLoc p)
  (LetStrictnessLazy, _) -> isWildcardConstructor pat
  (LetStrictnessStrict, LazyPat _ p) -> isWildcardConstructor (unLoc p)
  (LetStrictnessStrict, _) -> False

-- | Whether this pattern names a constructor and one wildcard per field.
--
-- A record pattern is not one, because @Con {}@ matches however many fields
-- there are, which is what the trick is there to notice.
isWildcardConstructor :: Pat GhcPs -> Bool
isWildcardConstructor = \case
  ParPat _ p -> isWildcardConstructor (unLoc p)
  ConPat {pat_args = args} -> case args of
    PrefixCon _ ps -> all (isWildcard . unLoc) ps
    InfixCon l r -> isWildcard (unLoc l) && isWildcard (unLoc r)
    RecCon _ -> False
  _ -> False

isWildcard :: Pat GhcPs -> Bool
isWildcard = \case
  WildPat _ -> True
  _ -> False
