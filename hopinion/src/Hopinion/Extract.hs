{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Turning a parse tree into facts.
--
-- This module grows with every new fact and never with a new rule, which is
-- the trade that keeps a rule small. It is therefore also the part to review
-- hardest: a fact that is wrong here is wrong for every rule that reads it.
module Hopinion.Extract
  ( ExtractInput (..),
    extractModuleContext,
    failedModuleContext,
    preprocessedModuleContext,
    instanceDeclName,
  )
where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs
import qualified GHC.Types.Name.Occurrence as Occ
import qualified GHC.Types.Name.Reader as Rdr
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import qualified GHC.Types.SrcLoc as SrcLoc
import Hopinion.Facts
import Hopinion.Parse

data ExtractInput = ExtractInput
  { extractInputModule :: !ModuleKey,
    extractInputRelPath :: !RelPath,
    extractInputComponent :: !ComponentKind,
    extractInputComponentName :: !ComponentName
  }

extractModuleContext :: ExtractInput -> ParsedModule -> ModuleContext
extractModuleContext input parsed =
  let rp = extractInputRelPath input
      mk = extractInputModule input
      ref = ModuleRef {moduleRefComponent = extractInputComponentName input, moduleRefModule = mk}
   in ModuleContext
        { moduleContextModule = mk,
          moduleContextPath = rp,
          moduleContextComponent = extractInputComponent input,
          moduleContextComponentName = extractInputComponentName input,
          moduleContextInstances = concatMap (instanceFactsOf rp ref) (hsmodDecls (unLoc (parsedModuleAst parsed))),
          moduleContextOutcome = ParsedOk
        }

-- | A module that did not parse still produces facts, because the project
-- layer has to treat the failure as an error rather than as a module with no
-- declarations.
failedModuleContext :: ExtractInput -> Position -> Text -> ModuleContext
failedModuleContext input errLoc errMsg = (emptyModuleContext input) {moduleContextOutcome = ParseFailed errLoc errMsg}

-- | A module that is declared and present but holds no Haskell to read.
preprocessedModuleContext :: ExtractInput -> ModuleContext
preprocessedModuleContext input = (emptyModuleContext input) {moduleContextOutcome = NotHaskellSource}

emptyModuleContext :: ExtractInput -> ModuleContext
emptyModuleContext input =
  ModuleContext
    { moduleContextModule = extractInputModule input,
      moduleContextPath = extractInputRelPath input,
      moduleContextComponent = extractInputComponent input,
      moduleContextComponentName = extractInputComponentName input,
      moduleContextInstances = [],
      moduleContextOutcome = ParsedOk
    }

spanOfLocated :: RelPath -> LHsDecl GhcPs -> Span
spanOfLocated rp ldecl = spanOfSrcSpan rp (getLocA ldecl)

spanOfSrcSpan :: RelPath -> SrcLoc.SrcSpan -> Span
spanOfSrcSpan rp s = case s of
  SrcLoc.RealSrcSpan rss _ ->
    Span
      { spanFile = rp,
        spanStart = Position {positionLine = SrcLoc.srcSpanStartLine rss, positionCol = SrcLoc.srcSpanStartCol rss},
        spanEnd = Position {positionLine = SrcLoc.srcSpanEndLine rss, positionCol = SrcLoc.srcSpanEndCol rss}
      }
  SrcLoc.UnhelpfulSpan _ -> wholeFileSpan rp

rdrText :: Rdr.RdrName -> Text
rdrText = T.pack . Occ.occNameString . Rdr.rdrNameOcc

-- | The name an instance declaration is known by, shared by the declaration
-- list and by every instance fact, so that a comment above an instance and a
instanceDeclName :: Text -> TypeHead -> DeclName
instanceDeclName cls th = DeclName (T.pack (unwords ["instance", T.unpack cls, T.unpack (typeHeadText th)]))

dropWildCard :: LHsSigWcType GhcPs -> LHsSigType GhcPs
dropWildCard = hswc_body

-- finding at that instance agree on one scope key.
instanceFactsOf :: RelPath -> ModuleRef -> LHsDecl GhcPs -> [InstanceFact]
instanceFactsOf rp ref ldecl =
  let sp = spanOfLocated rp ldecl
   in case unLoc ldecl of
        InstD _ (ClsInstD _ ci) -> case sigTypeHead (cid_poly_ty ci) of
          Just (cls, th) ->
            [ InstanceFact
                { instanceFactClass = cls,
                  instanceFactType = th,
                  instanceFactOrigin = OriginInstanceDecl,
                  instanceFactSpan = sp,
                  instanceFactScope = ScopeOfDecl ref (instanceDeclName cls th)
                }
            ]
          Nothing -> []
        DerivD _ dd -> case sigTypeHead (dropWildCard (deriv_type dd)) of
          Just (cls, th) ->
            [ InstanceFact
                { instanceFactClass = cls,
                  instanceFactType = th,
                  instanceFactOrigin = standaloneOrigin (deriv_strategy dd),
                  instanceFactSpan = sp,
                  instanceFactScope = ScopeOfDecl ref (instanceDeclName cls th)
                }
            ]
          Nothing -> []
        TyClD _ DataDecl {tcdLName = n, tcdDataDefn = defn} ->
          let subject = TypeHead (rdrText (unLoc n))
              scope = ScopeOfDecl ref (DeclName (rdrText (unLoc n)))
           in [ InstanceFact
                  { instanceFactClass = cls,
                    -- The instance head type is the enclosing declaration. The
                    -- type in a via clause is the representation, and reading
                    -- it as the subject would produce obligations nothing can
                    -- satisfy.
                    instanceFactType = subject,
                    instanceFactOrigin = origin,
                    instanceFactSpan = sp,
                    instanceFactScope = scope
                  }
              | (cls, origin) <- derivedClasses defn
              ]
        _ -> []

standaloneOrigin :: Maybe (LDerivStrategy GhcPs) -> InstanceOrigin
standaloneOrigin = \case
  Just (L _ (ViaStrategy (XViaStrategyPs _ sigTy))) -> OriginDerivingVia (viaHead sigTy)
  _ -> OriginStandaloneDeriving

derivedClasses :: HsDataDefn GhcPs -> [(Text, InstanceOrigin)]
derivedClasses defn =
  [ (cls, origin)
  | L _ clause <- dd_derivs defn,
    let origin = clauseOrigin (deriv_clause_strategy clause),
    cls <- mapMaybe className (clauseTypes (deriv_clause_tys clause))
  ]
  where
    className sigTy = fmap fst (sigTypeHeadOrClassOnly sigTy)

clauseTypes :: LDerivClauseTys GhcPs -> [LHsSigType GhcPs]
clauseTypes (L _ dct) = case dct of
  DctSingle _ t -> [t]
  DctMulti _ ts -> ts

clauseOrigin :: Maybe (LDerivStrategy GhcPs) -> InstanceOrigin
clauseOrigin = \case
  Nothing -> OriginDerivingUnspecified
  Just (L _ s) -> case s of
    StockStrategy _ -> OriginDerivingStock
    AnyclassStrategy _ -> OriginDerivingAnyclass
    NewtypeStrategy _ -> OriginDerivingNewtype
    ViaStrategy (XViaStrategyPs _ sigTy) -> OriginDerivingVia (viaHead sigTy)

-- | A derived class name applied to nothing, as it appears in a deriving
-- clause, where the subject type is the enclosing declaration rather than an
-- argument.
sigTypeHeadOrClassOnly :: LHsSigType GhcPs -> Maybe (Text, [LHsType GhcPs])
sigTypeHeadOrClassOnly sigTy = case unLoc sigTy of
  HsSig {sig_body = body} -> peelApp (peelType body)

-- | The representation type of a @via@ clause. Recorded so the origin says
-- what the source said, never used as the instance's subject.
viaHead :: LHsSigType GhcPs -> TypeHead
viaHead sigTy = TypeHead (maybe "?" fst (sigTypeHeadOrClassOnly sigTy))

-- | The class and the head of its first argument, which is what an instance
-- declaration's obligation is keyed on.
sigTypeHead :: LHsSigType GhcPs -> Maybe (Text, TypeHead)
sigTypeHead sigTy = do
  (cls, args) <- sigTypeHeadOrClassOnly sigTy
  case args of
    (a : _) -> do
      (subject, _) <- peelApp (peelType a)
      pure (cls, TypeHead subject)
    [] -> Nothing

-- | Strip the parts of a type that do not change what it is about: parens,
-- foralls, contexts and kind signatures.
peelType :: LHsType GhcPs -> LHsType GhcPs
peelType lt = case unLoc lt of
  HsParTy _ t -> peelType t
  HsForAllTy {hst_body = t} -> peelType t
  HsQualTy {hst_body = t} -> peelType t
  HsKindSig _ t _ -> peelType t
  HsDocTy _ t _ -> peelType t
  HsBangTy _ _ t -> peelType t
  _ -> lt

-- | The head type constructor and its arguments, with applications flattened.
peelApp :: LHsType GhcPs -> Maybe (Text, [LHsType GhcPs])
peelApp lt = go lt []
  where
    go t acc = case unLoc (peelType t) of
      HsTyVar _ _ n -> Just (rdrText (unLoc n), acc)
      HsAppTy _ f x -> go f (x : acc)
      HsAppKindTy _ f _ -> go f acc
      HsOpTy _ _ _ n _ -> Just (rdrText (unLoc n), acc)
      HsListTy _ _ -> Just ("[]", acc)
      HsTupleTy {} -> Just ("(,)", acc)
      HsFunTy {} -> Just ("->", acc)
      _ -> Nothing
