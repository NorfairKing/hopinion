{-# LANGUAGE LambdaCase #-}

-- | What the compiler wrote down about a module: the @.hie@ file for what it
-- names, the @.hi@ interface for what it declares.
--
-- Its own package because these are read by the @ghc@ library and hopinion
-- parses with @ghc-lib-parser@; both expose modules under @GHC.@, so one
-- module cannot import both without @PackageImports@.
-- hopinion itself only ever handles the two files as the opaque values here.
--
-- Each file is handed over whole, as the compiler's own type, so that a rule
-- wanting something nothing here reads can read it for itself: it depends on
-- @ghc@ and unwraps the value, and this package does not change.
-- What the shipped rules read out of them is a function over the whole file,
-- kept here so that every rule asks it the same way.
--
-- The version coupling that leaves is real and contained: the reader has to be
-- built by the compiler that built the code under check, which the Nix layer
-- arranges by taking both from one package set.
module Hopinion.Hie
  ( CompiledModule,
    compiledModuleHieFile,
    compiledModuleName,
    compiledModuleFile,
    compiledModuleGenerated,
    SourceRange (..),
    TypeConstructor (..),
    AppliedType (..),
    compiledModuleTypeAt,
    compiledModuleConstructorNamedAt,
    DeclaredType (..),
    compiledModuleDeclaredTypeAt,
    compiledModuleCallTypes,
    ResolvedName (..),
    compiledModuleNamesAt,
    VariableReference (..),
    compiledModuleVariableAt,
    EvidenceUse (..),
    compiledModuleEvidenceAt,
    compiledModuleArgumentsAt,
    Operands (..),
    compiledModuleOperandsAt,
    ArtifactUnreadable (..),
    renderArtifactUnreadable,
    readCompiledModule,
    CompiledInterface (..),
    readCompiledInterface,
    DeclaredInstance (..),
    compiledInterfaceInstances,
  )
where

import Control.Exception (SomeException, displayException, evaluate, fromException, tryJust)
import Control.Monad (guard)
import Data.Array (Array, bounds, (!))
import Data.Ix (inRange)
import Data.List (isPrefixOf, nub, sortOn)
import qualified Data.Map as M
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Data.FastString (unpackFS)
import GHC.Iface.Binary (CheckHiWay (..), TraceBinIFace (..), readBinIface)
import GHC.Iface.Ext.Binary (hie_file_result, readHieFileWithVersion)
import GHC.Iface.Ext.Types
  ( BindType (..),
    ContextInfo (..),
    EvBindDeps (..),
    EvVarSource (EvLetBind),
    HieAST (..),
    HieArgs (..),
    HieFile (..),
    HieType (..),
    HieTypeFlat,
    Identifier,
    IdentifierDetails (..),
    NodeAnnotation (..),
    NodeInfo (..),
    NodeOrigin (..),
    TypeIndex,
    getAsts,
    getSourcedNodeInfo,
    hieVersion,
    hie_asts,
  )
import GHC.Iface.Syntax (IfaceClsInst (..))
import GHC.Iface.Type (IfaceTyCon (..))
import GHC.Platform (genericPlatform)
import GHC.Platform.Profile (Profile (..))
import GHC.Settings.Config (cProjectVersion)
import GHC.Types.Name (Name, nameModule_maybe, nameOccName, nameSrcSpan)
import GHC.Types.Name.Cache (initNameCache)
import GHC.Types.Name.Occurrence (isDerivedOccName, occNameString)
import GHC.Types.SrcLoc (RealSrcSpan, SrcSpan (..), srcSpanEndCol, srcSpanEndLine, srcSpanStartCol, srcSpanStartLine)
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Unit.Module.ModIface (ModIface, mi_insts)
import Path (Abs, File, Path, Rel, parseRelFile, toFilePath)
import System.IO.Error (isDoesNotExistError)

-- | What every piece of evidence in a module was bound to, and every name's
-- type, which is what following evidence to the instance it came from takes.
data EvidenceIndex = EvidenceIndex
  { evidenceIndexDeps :: !(M.Map Name [Name]),
    evidenceIndexTypes :: !(M.Map Name TypeIndex)
  }

-- | One module's @.hie@ file, as the compiler wrote it.
--
-- The constructor stays here, so that what is worked out of the file once per
-- read cannot disagree with the file.
data CompiledModule = CompiledModule
  { compiledModuleHieFile :: !HieFile,
    -- | What this module's generated code named: one set of names per splice
    -- expansion.
    -- Worked out once per read, since a rule asks it once per pair of names.
    --
    -- Generated code arrives as one node carrying the union of every name it
    -- produced, where ordinary code spreads its names across a leaf each. So a
    -- node naming two things is the only place two names can be known to have
    -- arrived together, which is what @genValidSpec \@T@ needs and a
    -- module-wide name set cannot give.
    --
    -- A @.hie@ file keeps no shape for generated code, so which class went
    -- with which type comes from the interface instead.
    compiledModuleGenerated :: ![Set Text],
    -- | Where each piece of evidence in the module came from.
    --
    -- Deliberately lazy: it takes a walk over the whole file, and only a rule
    -- asking which instance was used at some code needs it, once per read
    -- rather than once per question.
    -- [allow:HsStrictFields] Built on the first question about evidence, not on every read.
    compiledModuleEvidence :: EvidenceIndex
  }

compiledModuleName :: CompiledModule -> Text
compiledModuleName = T.pack . moduleNameString . moduleName . hie_module . compiledModuleHieFile

-- | The source file GHC compiled, as GHC was given it: relative to the
-- package, not the repository. A module name does not identify a module, and
-- two @Main@s are told apart by this and nothing else.
--
-- Nothing when GHC recorded something that is not a package-relative file, an
-- absolute path included. Such a build says nothing that tells its own modules
-- apart, so whatever matches a module against one of these has nothing to
-- match on and must match none rather than guess.
compiledModuleFile :: CompiledModule -> Maybe (Path Rel File)
compiledModuleFile = parseRelFile . hie_hs_file . compiledModuleHieFile

generatedIn :: HieFile -> [Set Text]
generatedIn = concatMap generatedOf . M.elems . getAsts . hie_asts

-- | A range of the source a module was compiled from, counted the way GHC
-- counts: lines and columns from one, and the end column one past the last
-- character.
--
-- Its own type rather than a span from the parser, because this package sees
-- neither the parser nor hopinion.
-- A parse and a @.hie@ file of one module count the same way, so a range read
-- off one names the same code in the other.
data SourceRange = SourceRange
  { sourceRangeStartLine :: !Int,
    sourceRangeStartColumn :: !Int,
    sourceRangeEndLine :: !Int,
    sourceRangeEndColumn :: !Int
  }
  deriving (Show, Eq)

-- | A type constructor, told apart from another of the same name by the module
-- that defines it.
data TypeConstructor = TypeConstructor
  { typeConstructorModule :: !Text,
    typeConstructorName :: !Text
  }
  deriving (Show, Eq)

-- | The constructor at the head of a type, with the constructor at the head of
-- each argument it is applied to.
--
-- The arguments are what tell one instance of a data family from another, since
-- every instance has the family at its head.
-- An argument whose head is not a constructor, such as a type variable, is
-- 'Nothing'.
data AppliedType = AppliedType
  { appliedTypeConstructor :: !TypeConstructor,
    appliedTypeArguments :: ![Maybe TypeConstructor]
  }
  deriving (Show, Eq)

-- | The head of the type the compiler gave the code written at exactly this
-- range, such as a pattern.
--
-- Nothing when the compiler gave that code no type, or gave it one whose head
-- is not a constructor, such as a type variable or a function type.
-- A synonym is not seen through.
-- A @.hie@ file keeps one copy of each type, written the way some code in the
-- module first wrote it, so a type can come back written as one of its synonyms
-- even where the code at this range never names that synonym.
-- 'compiledModuleConstructorNamedAt' is what resolves a synonym.
compiledModuleTypeAt :: CompiledModule -> SourceRange -> Maybe AppliedType
compiledModuleTypeAt compiled range =
  let file = compiledModuleHieFile compiled
   in listToMaybe
        [ th
        | info <- nodeInfosAt range file,
          ty <- nodeType info,
          Just th <- [appliedTypeOf (hie_types file) ty]
        ]

-- | The type constructor that the code written at exactly this range names,
-- such as the head of the right-hand side of a type synonym.
--
-- Nothing when that code names no type constructor, such as a type variable.
compiledModuleConstructorNamedAt :: CompiledModule -> SourceRange -> Maybe TypeConstructor
compiledModuleConstructorNamedAt compiled range =
  listToMaybe
    [ tc
    | info <- nodeInfosAt range (compiledModuleHieFile compiled),
      Right name <- M.keys (nodeIdentifiers info),
      Just tc <- [typeConstructorOfName name]
    ]

-- | What a type signature says about a name.
data DeclaredType
  = -- | A signature gives the name a type from one type to another, neither of
    -- which is a function or has a type variable or a constraint in it.
    DeclaredTypeMonomorphicFunction
  | -- | No signature does, or no name is bound there.
    DeclaredTypeOther
  deriving (Show, Eq)

-- | What a type signature says about the name bound at exactly this range,
-- such as the name of a function in its definition.
--
-- The type is the one the compiler gave the name, which is the signature's
-- with any synonym in it as written.
-- An instance method is not one, because its signature is the class's.
compiledModuleDeclaredTypeAt :: CompiledModule -> SourceRange -> DeclaredType
compiledModuleDeclaredTypeAt compiled range =
  let file = compiledModuleHieFile compiled
      types = hie_types file
      bound :: [(Name, TypeIndex)]
      bound =
        [ (name, ty)
        | ast <- M.elems (getAsts (hie_asts file)),
          node <- nodesAt range ast,
          (Right name, details) <- identifiersAt node,
          any isRegularBind (S.toList (identInfo details)),
          Just ty <- [identType details]
        ]
      hasSignature :: Name -> Bool
      hasSignature name =
        or
          [ any isTypeSignature (S.toList (identInfo details))
          | ast <- M.elems (getAsts (hie_asts file)),
            node <- nodesUnder ast,
            (Right n, details) <- identifiersAt node,
            n == name
          ]
   in case bound of
        [(name, ty)]
          | hasSignature name,
            isMonomorphicFunction types ty ->
              DeclaredTypeMonomorphicFunction
        _ -> DeclaredTypeOther

isRegularBind :: ContextInfo -> Bool
isRegularBind = \case
  ValBind RegularBind _ _ -> True
  _ -> False

isTypeSignature :: ContextInfo -> Bool
isTypeSignature = \case
  TyDecl -> True
  _ -> False

-- | Whether a type is a function from one type to another, neither of which
-- is a function or has a type variable or a constraint in it.
isMonomorphicFunction :: Array TypeIndex HieTypeFlat -> TypeIndex -> Bool
isMonomorphicFunction types i =
  let at :: TypeIndex -> Maybe HieTypeFlat
      at j = if inRange (bounds types) j then Just (types ! j) else Nothing
      isFunctionType :: TypeIndex -> Bool
      isFunctionType j = case at j of
        Just (HFunTy {}) -> True
        _ -> False
      monomorphic :: TypeIndex -> Bool
      monomorphic j = case at j of
        Nothing -> False
        Just t -> case t of
          HTyConApp _ (HieArgs args) -> all (monomorphic . snd) args
          HAppTy f (HieArgs args) -> monomorphic f && all (monomorphic . snd) args
          HFunTy multiplicity argument result -> all monomorphic [multiplicity, argument, result]
          HLitTy _ -> True
          HCastTy inner -> monomorphic inner
          HTyVarTy _ -> False
          HForAllTy _ _ -> False
          HQualTy _ _ -> False
          HCoercionTy -> False
      oneSide :: TypeIndex -> Bool
      oneSide j = monomorphic j && not (isFunctionType j)
   in case at i of
        Just (HFunTy _ argument result) -> oneSide argument && oneSide result
        _ -> False

-- | The types this module calls a function at, where the type is the one an
-- instance of one of these classes was handed over for at the call.
--
-- Read off the instance rather than off the function's type, because the
-- instance is what says which type a constrained function was used at, however
-- far into its type that type sits, and whether it was written as @f \@T@ or
-- inferred.
-- The compiler records the instance it handed over as evidence on the
-- outermost of the name, its type application, @f \@T@, and parentheses
-- around either.
-- That code starts with the name, once parentheses are looked into, which is
-- how a call is told from evidence handed to anything else.
--
-- Only instances whose head is a type constructor: inside code polymorphic in
-- the type, the instance is the caller's, and there is no type to name.
compiledModuleCallTypes :: CompiledModule -> Text -> [Text] -> [TypeConstructor]
compiledModuleCallTypes compiled function classes =
  let file = compiledModuleHieFile compiled
      callsFunction :: HieAST TypeIndex -> Bool
      callsFunction node =
        or
          [ T.pack (occNameString (nameOccName n)) == function
          | first <- leftmostUnder node,
            (Right n, _) <- identifiersAt first
          ]
   in [ tc
      | ast <- M.elems (getAsts (hie_asts file)),
        node <- nodesUnder ast,
        (_, details) <- identifiersAt node,
        any isEvidenceUse (S.toList (identInfo details)),
        callsFunction node,
        Just ty <- [identType details],
        Just tc <- [instanceTypeOf (hie_types file) classes ty]
      ]

-- | A name, told apart from another of the same name by the module that
-- defines it, such as Prelude's @div@ and an HTML combinator called @div@.
data ResolvedName = ResolvedName
  { resolvedNameModule :: !Text,
    resolvedNameName :: !Text
  }
  deriving (Show, Eq)

-- | Every name the code written at exactly this range refers to, with the
-- module that defines it.
--
-- Only names a module defines, since a local variable has no module to tell
-- it apart by.
-- Only names the source wrote there, as far as 'writtenInfos' can tell,
-- and not the ones of the code the compiler generated at the same range, such
-- as the @fromInteger@ a literal is wrapped in, or the dictionary
-- constructor of the class at an instance head.
-- Not the instances the compiler handed over there, which are what
-- 'compiledModuleEvidenceAt' is for.
compiledModuleNamesAt :: CompiledModule -> SourceRange -> [ResolvedName]
compiledModuleNamesAt compiled range =
  nub
    [ resolved
    | ast <- M.elems (getAsts (hie_asts (compiledModuleHieFile compiled))),
      node <- nodesAt range ast,
      info <- writtenInfos node,
      (Right name, details) <- M.toList (nodeIdentifiers info),
      not (any isEvidence (S.toList (identInfo details))),
      not (isDerivedOccName (nameOccName name)),
      Just resolved <- [resolvedNameOf name]
    ]

-- | A name with the module that defines it, which a local name has none of.
resolvedNameOf :: Name -> Maybe ResolvedName
resolvedNameOf name = do
  defining <- nameModule_maybe name
  pure
    ResolvedName
      { resolvedNameModule = T.pack (moduleNameString (moduleName defining)),
        resolvedNameName = T.pack (occNameString (nameOccName name))
      }

-- | What a variable refers to.
data VariableReference
  = -- | A name a module defines.
    VariableReferenceDefined !ResolvedName
  | -- | A local name, told apart from every other one by the range of the
    -- name where it is bound, in the source of the module that binds it.
    VariableReferenceLocal !SourceRange
  deriving (Show, Eq)

-- | What the code written at exactly this range refers to, when that code is
-- a variable and nothing else, such as no parentheses around one.
--
-- The compiler's answer rather than the spelling, so that a local name
-- shadowing another is the one it refers to.
compiledModuleVariableAt :: CompiledModule -> SourceRange -> Maybe VariableReference
compiledModuleVariableAt compiled range =
  let nodes :: [HieAST TypeIndex]
      nodes = concatMap (nodesAt range) (M.elems (getAsts (hie_asts (compiledModuleHieFile compiled))))
      references :: [VariableReference]
      references =
        nub
          [ reference
          | node <- nodes,
            info <- writtenInfos node,
            (Right name, details) <- M.toList (nodeIdentifiers info),
            not (any isEvidence (S.toList (identInfo details))),
            Just reference <- [variableReferenceOf name]
          ]
   in case references of
        [reference] | any (writtenAs "HsVar") nodes -> Just reference
        _ -> Nothing

variableReferenceOf :: Name -> Maybe VariableReference
variableReferenceOf name = case resolvedNameOf name of
  Just resolved -> Just (VariableReferenceDefined resolved)
  Nothing -> case nameSrcSpan name of
    RealSrcSpan sp _ -> Just (VariableReferenceLocal (rangeOf sp))
    UnhelpfulSpan _ -> Nothing

-- | One instance the compiler handed over to some code.
data EvidenceUse = EvidenceUse
  { evidenceUseClass :: !TypeConstructor,
    -- | The outermost instance the compiler chose, by the name and module of
    -- its dictionary function, such as @$fNumWord8@ from @GHC.Internal.Word@,
    -- or @$fShowMaybe@ for @Show (Maybe Int)@.
    --
    -- Nothing for evidence that came from no instance: evidence the code's
    -- caller handed over, a superclass of it included, and evidence the
    -- compiler builds itself, such as for @Coercible@, @Typeable@, @KnownNat@
    -- or @HasField@.
    --
    -- What a rule matches on when it cares which instance was used, because
    -- unlike 'evidenceUseType' it does not depend on how the module wrote the
    -- type.
    evidenceUseInstance :: !(Maybe ResolvedName),
    -- | Every instance the outermost one was built out of, however deep, each
    -- once and in the order of their modules and names: @$fShowInt@ for
    -- @Show (Maybe Int)@.
    --
    -- Which is what says what a wrapper's instance is at, such as the
    -- @ByteString@ instance an instance for @Identity ByteString@ was built
    -- from, where the type is a synonym the module cannot see through.
    evidenceUseBuiltFrom :: ![ResolvedName],
    -- | The type the instance is for: the class's last argument, for the
    -- reason 'declaredInstanceOf' takes the last one.
    --
    -- Best effort as to synonyms.
    -- A @.hie@ file keeps one copy of each type, written however the
    -- compiler first met it in the module, synonyms included, and records
    -- nowhere what a synonym stands for.
    -- So the type can come back as any synonym of it the module mentions,
    -- its own, an imported one or one from base such as @String@, even where
    -- the code at the range wrote the type itself, and the type a synonym was
    -- written for can come back in its place.
    -- Where the chosen instance has another head than the type as written,
    -- as @Monoid [a]@ does for @String@, it is the instance's type instead,
    -- whose arguments the instance leaves open are Nothing even where the
    -- code fixed them.
    --
    -- Nothing when the type's head is not a constructor, such as inside code
    -- that is polymorphic in it, where the instance is the caller's.
    evidenceUseType :: !(Maybe AppliedType)
  }
  deriving (Show, Eq)

-- | Every instance handed over to the code written at exactly this range,
-- such as the name of a constrained function, with the class it is an
-- instance of; each once, in the order of the classes, then the instances,
-- then the types.
--
-- The compiler records the instances a function was used at on the
-- outermost of the name, a type application whose function it is, and
-- parentheses around either, so all of those are asked.
-- Nothing else that encloses the code is, because evidence recorded there is
-- for something else.
--
-- The range is the one a parse gives the expression, which for an operator
-- in backticks includes the backticks: the name inside them alone is not one
-- the compiler recorded anything at.
--
-- Not the call stack a function with a @HasCallStack@ constraint is handed,
-- which is an implicit parameter rather than an instance of a class.
compiledModuleEvidenceAt :: CompiledModule -> SourceRange -> [EvidenceUse]
compiledModuleEvidenceAt compiled range =
  let file = compiledModuleHieFile compiled
      types = hie_types file
      index = compiledModuleEvidence compiled
      typeOfInstance :: Name -> Maybe AppliedType
      typeOfInstance dfun = do
        ty <- M.lookup dfun (evidenceIndexTypes index)
        constraint <- constraintOf types ty
        constraintType constraint
      useOf :: Name -> Constraint -> EvidenceUse
      useOf name written =
        let chosen = chosenInstance compiled (constraintClass written) name
         in EvidenceUse
              { evidenceUseClass = constraintClass written,
                evidenceUseInstance = chosen >>= resolvedNameOf . chosenDictionary,
                evidenceUseBuiltFrom =
                  sortOn
                    (\n -> (resolvedNameModule n, resolvedNameName n))
                    (nub (mapMaybe resolvedNameOf (maybe [] chosenBuiltFrom chosen))),
                evidenceUseType = seenThrough (constraintType written) (chosen >>= typeOfInstance . chosenDictionary)
              }
   in sortOn evidenceUseKey $
        nub
          [ useOf name written
          | ast <- M.elems (getAsts (hie_asts file)),
            node <- callNodesUnder (callNodesAt range ast),
            (Right name, details) <- identifiersAt node,
            any isEvidenceUse (S.toList (identInfo details)),
            Just ty <- [identType details],
            Just written <- [constraintOf types ty],
            not (isImplicitParameter (constraintClass written))
          ]

-- | What 'compiledModuleEvidenceAt' orders by, which tells any two different
-- uses apart.
evidenceUseKey :: EvidenceUse -> ((Text, Text), Maybe (Text, Text), Maybe ((Text, Text), [Maybe (Text, Text)]), [(Text, Text)])
evidenceUseKey use =
  let constructorKey :: TypeConstructor -> (Text, Text)
      constructorKey tc = (typeConstructorModule tc, typeConstructorName tc)
      nameKey :: ResolvedName -> (Text, Text)
      nameKey n = (resolvedNameModule n, resolvedNameName n)
   in ( constructorKey (evidenceUseClass use),
        nameKey <$> evidenceUseInstance use,
        (\at -> (constructorKey (appliedTypeConstructor at), map (fmap constructorKey) (appliedTypeArguments at))) <$> evidenceUseType use,
        map nameKey (evidenceUseBuiltFrom use)
      )

-- | The type the code wrote, unless the instance the compiler chose for it
-- has another head.
seenThrough :: Maybe AppliedType -> Maybe AppliedType -> Maybe AppliedType
seenThrough written chosen = case (written, chosen) of
  (_, Nothing) -> written
  (Just w, Just c)
    | appliedTypeConstructor w == appliedTypeConstructor c -> Just w
  (_, Just c) -> Just c

-- | The instance the compiler chose for one piece of evidence, and the
-- instances it built that one's dictionary out of.
data Chosen = Chosen
  { chosenDictionary :: !Name,
    chosenBuiltFrom :: ![Name]
  }

-- | The instance of this class the compiler chose for one piece of evidence,
-- by following what it was bound to until an instance.
--
-- One binding builds a dictionary out of exactly one instance and the
-- evidence that instance needs, which is how the instances it was built out
-- of are found.
-- That evidence can be for the same class, such as @Ord Int@ for
-- @Ord (Maybe Int)@, so an instance is preferred over evidence, and a binding
-- naming more than one instance names none.
--
-- Evidence that was bound to no instance has none: evidence the caller
-- handed over has no binding, its superclass is bound to a selector, and
-- what the compiler builds itself is bound to a constructor.
-- An instance is told from those by the name the compiler gives every
-- dictionary function, which starts with @$f@.
chosenInstance :: CompiledModule -> TypeConstructor -> Name -> Maybe Chosen
chosenInstance compiled cls =
  let index = compiledModuleEvidence compiled
      types = hie_types (compiledModuleHieFile compiled)
      isOfClass :: Name -> Bool
      isOfClass dep = isJust $ do
        ty <- M.lookup dep (evidenceIndexTypes index)
        constraint <- constraintOf types ty
        guard (constraintClass constraint == cls)
      isLocal :: Name -> Bool
      isLocal = isNothing . nameModule_maybe
      instancesUnder :: Set Name -> [Name] -> [Name]
      instancesUnder seen deps =
        concat
          [ if isDictionaryFunction dep
              then [dep]
              else
                if isLocal dep && S.notMember dep seen
                  then instancesUnder (S.insert dep seen) (M.findWithDefault [] dep (evidenceIndexDeps index))
                  else []
          | dep <- deps
          ]
      go :: Set Name -> Name -> Maybe Chosen
      go seen name = do
        deps <- M.lookup name (evidenceIndexDeps index)
        let instances = [dep | dep <- deps, isDictionaryFunction dep, isOfClass dep]
        let evidence = [dep | dep <- deps, isLocal dep, S.notMember dep seen, isOfClass dep]
        case (instances, evidence) of
          ([dfun], _) ->
            Just
              Chosen
                { chosenDictionary = dfun,
                  chosenBuiltFrom = instancesUnder seen (filter (/= dfun) deps)
                }
          ([], [dep]) -> go (S.insert dep seen) dep
          _ -> Nothing
   in \name -> go (S.singleton name) name

-- | Whether a name is an instance's dictionary function, by the name the
-- compiler gives every one.
isDictionaryFunction :: Name -> Bool
isDictionaryFunction name =
  isJust (nameModule_maybe name) && "$f" `isPrefixOf` occNameString (nameOccName name)

evidenceIndexOf :: HieFile -> EvidenceIndex
evidenceIndexOf file =
  let identified =
        [ (name, details)
        | ast <- M.elems (getAsts (hie_asts file)),
          node <- nodesUnder ast,
          (Right name, details) <- identifiersAt node
        ]
   in EvidenceIndex
        { evidenceIndexDeps =
            M.fromList
              [ (name, getEvBindDeps deps)
              | (name, details) <- identified,
                EvidenceVarBind (EvLetBind deps) _ _ <- S.toList (identInfo details)
              ],
          evidenceIndexTypes = M.fromList [(name, ty) | (name, details) <- identified, Just ty <- [identType details]]
        }

-- | Whether evidence is an implicit parameter rather than an instance: the
-- class implicit parameters are, or @HasCallStack@, the synonym for the one a
-- call stack is passed as, which is what the compiler writes when the code
-- did.
isImplicitParameter :: TypeConstructor -> Bool
isImplicitParameter c =
  (typeConstructorModule c == T.pack "GHC.Classes" && typeConstructorName c == T.pack "IP")
    || (T.pack "Stack.Types" `T.isSuffixOf` typeConstructorModule c && typeConstructorName c == T.pack "HasCallStack")

-- | The arguments the function written at exactly this range is applied to,
-- in the order they are written, for a function written prefix.
--
-- The function may be in parentheses, have a type application, or be applied
-- in parentheses and then applied again, as in @(f x) y@: none of those change
-- which arguments it is applied to.
-- An argument is the code the compiler applied it to, so @f x $ y@ has one.
--
-- For an operator, which is applied to the code on either side of it, ask
-- 'compiledModuleOperandsAt' instead: an operator in a right section is
-- applied the way a function written prefix is, and this would read the
-- section's operand as its first argument.
compiledModuleArgumentsAt :: CompiledModule -> SourceRange -> [SourceRange]
compiledModuleArgumentsAt compiled range =
  let go :: [SourceRange] -> [HieAST TypeIndex] -> [SourceRange]
      go args = \case
        current : parent : rest
          | writtenAs "HsPar" parent && map nodeSpan (nodeChildren parent) == [nodeSpan current] ->
              go args (parent : rest)
          | writtenAs "HsAppType" parent && isFirstChild current parent ->
              go args (parent : rest)
          | writtenAs "HsApp" parent && not (writtenAs "OpApp" parent) && isFirstChild current parent ->
              go (args ++ [rangeOf (nodeSpan c) | c <- drop 1 (nodeChildren parent)]) (parent : rest)
        _ -> args
   in go [] (enclosingAt range (compiledModuleHieFile compiled))

-- | What an operator is applied to: the code on its left and the code on its
-- right, either of which a section leaves out.
data Operands = Operands
  { operandsLeft :: !(Maybe SourceRange),
    operandsRight :: !(Maybe SourceRange)
  }
  deriving (Show, Eq)

-- | The operands of the operator written at exactly this range, grouped the
-- way the compiler grouped them by fixity.
--
-- That is the point of asking the compiler: a parser has no fixities, and
-- reads @n \`div\` 2 ^ e@ as dividing by @2@ where the compiler divides by
-- @2 ^ e@.
compiledModuleOperandsAt :: CompiledModule -> SourceRange -> Operands
compiledModuleOperandsAt compiled range =
  case enclosingAt range (compiledModuleHieFile compiled) of
    operator : parent : _
      | writtenAs "OpApp" parent || writtenAs "HsApp" parent ->
          let here :: SourceRange
              here = rangeOf (nodeSpan operator)
              ranges :: [SourceRange]
              ranges = map (rangeOf . nodeSpan) (nodeChildren parent)
           in Operands
                { operandsLeft = listToMaybe (reverse [r | r <- ranges, rangeEnd r <= rangeStart here]),
                  operandsRight = listToMaybe [r | r <- ranges, rangeEnd here <= rangeStart r]
                }
    _ ->
      Operands
        { operandsLeft = Nothing,
          operandsRight = Nothing
        }

-- | The node at exactly this range, followed by every node enclosing it, the
-- innermost first; nothing when no node is at exactly this range.
enclosingAt :: SourceRange -> HieFile -> [HieAST TypeIndex]
enclosingAt range file =
  let go :: HieAST TypeIndex -> [HieAST TypeIndex]
      go ast
        | rangeOf (nodeSpan ast) == range = [ast]
        | otherwise =
            case [path | c <- nodeChildren ast, rangeContains (rangeOf (nodeSpan c)) range, let path = go c, not (null path)] of
              path : _ -> path ++ [ast]
              [] -> []
   in case [path | ast <- M.elems (getAsts (hie_asts file)), let path = go ast, not (null path)] of
        path : _ -> path
        [] -> []

-- | Whether the source wrote this node as this constructor, as opposed to
-- the code the compiler generated at the same range.
writtenAs :: String -> HieAST a -> Bool
writtenAs constructor ast =
  or
    [ unpackFS (nodeAnnotConstr annotation) == constructor
    | info <- writtenInfos ast,
      annotation <- S.toList (nodeAnnotations info)
    ]

-- | What the compiler recorded of the source at a node: its record of the
-- source, and also its record of the code it generated where it kept no
-- record of the source, or one that says only that it expanded it.
--
-- After a bind in a do block, the compiler records the inside of a section it
-- expanded as generated code alone, although the operator and its operand
-- are written there; without this, such a section would have no operator.
writtenInfos :: HieAST a -> [NodeInfo a]
writtenInfos ast =
  let infos = getSourcedNodeInfo (sourcedNodeInfo ast)
      source = M.lookup SourceInfo infos
      onlyExpanded :: Bool
      onlyExpanded = case S.toList . nodeAnnotations <$> source of
        Just annotations -> all (\annotation -> unpackFS (nodeAnnotConstr annotation) == "XExpr") annotations
        Nothing -> True
   in concat
        [ maybe [] pure source,
          [generated | onlyExpanded, Just generated <- [M.lookup GeneratedInfo infos]]
        ]

isFirstChild :: HieAST a -> HieAST a -> Bool
isFirstChild child parent = case nodeChildren parent of
  first : _ -> nodeSpan first == nodeSpan child
  [] -> False

rangeStart :: SourceRange -> (Int, Int)
rangeStart r = (sourceRangeStartLine r, sourceRangeStartColumn r)

rangeEnd :: SourceRange -> (Int, Int)
rangeEnd r = (sourceRangeEndLine r, sourceRangeEndColumn r)

-- | Whether a node is part of the call of the code at a range.
data CallPart
  = CallPartIncluded
  | CallPartExcluded

-- | The nodes under one node that are part of the call of the code at a
-- range, and whether that node is.
data CallNodes = CallNodes
  { callNodesUnder :: ![HieAST TypeIndex],
    callNodesPart :: !CallPart
  }

-- | The nodes at exactly this range, and each node that encloses only them as
-- the code it applies or groups: a type application whose function is one of
-- them, and parentheses around one of them.
--
-- A type application's function is its first child, because its type
-- argument is under it too and the code at the range could be that argument.
callNodesAt :: SourceRange -> HieAST TypeIndex -> CallNodes
callNodesAt range ast =
  let below :: [(HieAST TypeIndex, CallNodes)]
      below = [(c, callNodesAt range c) | c <- nodeChildren ast, rangeContains (rangeOf (nodeSpan c)) range]
      partOfCall :: CallPart -> Bool
      partOfCall = \case
        CallPartIncluded -> True
        CallPartExcluded -> False
      functionIsPart :: Bool
      functionIsPart = case nodeChildren ast of
        first : _ -> or [partOfCall (callNodesPart cn) | (c, cn) <- below, nodeSpan c == nodeSpan first]
        [] -> False
      part :: CallPart
      part
        | rangeOf (nodeSpan ast) == range = CallPartIncluded
        | hasAnnotation "HsAppType" ast && functionIsPart = CallPartIncluded
        | hasAnnotation "HsPar" ast && any (partOfCall . callNodesPart . snd) below = CallPartIncluded
        | otherwise = CallPartExcluded
   in CallNodes
        { callNodesUnder =
            [ast | partOfCall part]
              ++ concatMap (callNodesUnder . snd) below,
          callNodesPart = part
        }

hasAnnotation :: String -> HieAST a -> Bool
hasAnnotation constructor ast =
  or
    [ unpackFS (nodeAnnotConstr annotation) == constructor
    | info <- M.elems (getSourcedNodeInfo (sourcedNodeInfo ast)),
      annotation <- S.toList (nodeAnnotations info)
    ]

-- | The class and type of the constraint one piece of evidence is for, read
-- off its type, which does not say which instance it came from.
data Constraint = Constraint
  { constraintClass :: !TypeConstructor,
    constraintType :: !(Maybe AppliedType)
  }

-- | The constraint a piece of evidence is for.
--
-- An instance that needs others has its context in front, which is stepped
-- over.
constraintOf :: Array TypeIndex HieTypeFlat -> TypeIndex -> Maybe Constraint
constraintOf types i
  | not (inRange (bounds types) i) = Nothing
  | otherwise = case types ! i of
      HTyConApp tc (HieArgs args) -> do
        cls <- typeConstructorOfName (ifaceTyConName tc)
        pure
          Constraint
            { constraintClass = cls,
              constraintType = case reverse args of
                (_, a) : _ -> appliedTypeOf types a
                [] -> Nothing
            }
      HForAllTy _ body -> constraintOf types body
      HQualTy _ body -> constraintOf types body
      HTyVarTy _ -> Nothing
      HAppTy _ _ -> Nothing
      HFunTy {} -> Nothing
      HLitTy _ -> Nothing
      HCastTy _ -> Nothing
      HCoercionTy -> Nothing

nodesUnder :: HieAST a -> [HieAST a]
nodesUnder ast = ast : concatMap nodesUnder (nodeChildren ast)

-- | This node and the nodes for the code it starts with, where code in
-- parentheses is what the parentheses start with.
leftmostUnder :: HieAST a -> [HieAST a]
leftmostUnder ast =
  ast : case nodeChildren ast of
    first : _
      | srcSpanStartLine (nodeSpan first) == srcSpanStartLine (nodeSpan ast) && srcSpanStartCol (nodeSpan first) == srcSpanStartCol (nodeSpan ast) -> leftmostUnder first
      | hasAnnotation "HsPar" ast && isFunction first -> leftmostUnder first
    _ -> []

-- | Whether a node is a function rather than a call of one: a name, a type
-- application, or parentheses, which is what parentheses have to hold for
-- what they start with to be the function they are evidence for.
isFunction :: HieAST a -> Bool
isFunction ast = any (`hasAnnotation` ast) ["HsVar", "HsAppType", "HsPar"]

identifiersAt :: HieAST a -> [(Identifier, IdentifierDetails a)]
identifiersAt node = concatMap (M.toList . nodeIdentifiers) (M.elems (getSourcedNodeInfo (sourcedNodeInfo node)))

isEvidence :: ContextInfo -> Bool
isEvidence = \case
  EvidenceVarBind {} -> True
  EvidenceVarUse -> True
  _ -> False

isEvidenceUse :: ContextInfo -> Bool
isEvidenceUse = \case
  EvidenceVarUse -> True
  _ -> False

-- | The type an instance of one of these classes is for, from the type of the
-- evidence for it.
instanceTypeOf :: Array TypeIndex HieTypeFlat -> [Text] -> TypeIndex -> Maybe TypeConstructor
instanceTypeOf types classes i = do
  constraint <- constraintOf types i
  guard (typeConstructorName (constraintClass constraint) `elem` classes)
  appliedTypeConstructor <$> constraintType constraint

nodeInfosAt :: SourceRange -> HieFile -> [NodeInfo TypeIndex]
nodeInfosAt range file =
  [ info
  | ast <- M.elems (getAsts (hie_asts file)),
    node <- nodesAt range ast,
    info <- M.elems (getSourcedNodeInfo (sourcedNodeInfo node))
  ]

-- | Every node at exactly this range, descending only into the nodes that
-- contain it, since a node's children lie within it.
nodesAt :: SourceRange -> HieAST a -> [HieAST a]
nodesAt range ast =
  [ast | rangeOf (nodeSpan ast) == range]
    ++ concatMap (nodesAt range) [c | c <- nodeChildren ast, rangeContains (rangeOf (nodeSpan c)) range]

rangeContains :: SourceRange -> SourceRange -> Bool
rangeContains outer inner =
  (sourceRangeStartLine outer, sourceRangeStartColumn outer) <= (sourceRangeStartLine inner, sourceRangeStartColumn inner)
    && (sourceRangeEndLine inner, sourceRangeEndColumn inner) <= (sourceRangeEndLine outer, sourceRangeEndColumn outer)

rangeOf :: RealSrcSpan -> SourceRange
rangeOf sp =
  SourceRange
    { sourceRangeStartLine = srcSpanStartLine sp,
      sourceRangeStartColumn = srcSpanStartCol sp,
      sourceRangeEndLine = srcSpanEndLine sp,
      sourceRangeEndColumn = srcSpanEndCol sp
    }

-- | The head of one of the file's types, with the heads of the arguments a
-- reader of the code would write, which leaves out the invisible ones such as
-- kinds.
--
-- An index out of the file's own table is not one the compiler writes, and is
-- read as a type with no constructor rather than trusted.
appliedTypeOf :: Array TypeIndex HieTypeFlat -> TypeIndex -> Maybe AppliedType
appliedTypeOf types i
  | not (inRange (bounds types) i) = Nothing
  | otherwise = case types ! i of
      HTyConApp tc (HieArgs args) -> do
        constructor <- typeConstructorOfName (ifaceTyConName tc)
        pure
          AppliedType
            { appliedTypeConstructor = constructor,
              appliedTypeArguments = [appliedTypeConstructor <$> appliedTypeOf types a | (True, a) <- args]
            }
      HTyVarTy _ -> Nothing
      HAppTy _ _ -> Nothing
      HForAllTy _ _ -> Nothing
      HFunTy {} -> Nothing
      HQualTy _ _ -> Nothing
      HLitTy _ -> Nothing
      HCastTy _ -> Nothing
      HCoercionTy -> Nothing

typeConstructorOfName :: Name -> Maybe TypeConstructor
typeConstructorOfName name = do
  defining <- nameModule_maybe name
  pure
    TypeConstructor
      { typeConstructorModule = T.pack (moduleNameString (moduleName defining)),
        typeConstructorName = T.pack (occNameString (nameOccName name))
      }

-- | Why a file the compiler was supposed to have written could not be read.
--
-- One constructor, because there is one answer to give: the reader threw, and
-- what it threw is GHC's own words about a binary format this build does not
-- speak. Named rather than left as a bare 'Text' so that a caller has to
-- render it before showing it to anybody.
newtype ArtifactUnreadable = ArtifactUnreadable Text

renderArtifactUnreadable :: ArtifactUnreadable -> Text
renderArtifactUnreadable (ArtifactUnreadable t) = t

-- | Read one @.hie@ file, or say why it could not be read.
--
-- A file written by another compiler is the expected failure, reported rather
-- than thrown so the caller can decide what knowing nothing means.
-- A file that is not there is thrown, so that the caller tells absence from
-- unreadability the way it would for any other file.
--
-- The version is asked of the file's header before the rest is read, because
-- GHC's own reader says which versions disagree on a line after the first,
-- which 'reason' drops.
readCompiledModule :: Path Abs File -> IO (Either ArtifactUnreadable CompiledModule)
readCompiledModule path = do
  result <- tryJust unlessAbsent $ do
    cache <- initNameCache 'z' []
    read' <- readHieFileWithVersion (\(version, _) -> version == hieVersion) cache (toFilePath path)
    case read' of
      Left (_, writer) -> pure (Left (writtenByAnother (TE.decodeUtf8Lenient writer)))
      Right found -> do
        let file = hie_file_result found
        let compiled =
              CompiledModule
                { compiledModuleHieFile = file,
                  compiledModuleGenerated = generatedIn file,
                  compiledModuleEvidence = evidenceIndexOf file
                }
        -- Forced inside the catch, so a file this compiler cannot read fails
        -- here rather than as an exception in the middle of a rule.
        _ <- evaluate (T.length (compiledModuleName compiled))
        _ <- evaluate (length (compiledModuleGenerated compiled))
        pure (Right compiled)
  pure $ case result of
    Left e -> Left (reason e)
    Right compiled -> compiled

-- | A file another compiler wrote, said with both compilers' versions, which
-- is what says which of the two builds to change.
writtenByAnother :: Text -> ArtifactUnreadable
writtenByAnother writer =
  ArtifactUnreadable
    ( T.pack
        ( unwords
            [ "GHC",
              T.unpack writer,
              "wrote it, and this build reads what GHC",
              cProjectVersion,
              "writes."
            ]
        )
    )

-- | Every exception but the one that says the file is not there.
unlessAbsent :: SomeException -> Maybe SomeException
unlessAbsent e = case fromException e of
  Just io | isDoesNotExistError io -> Nothing
  _ -> Just e

-- | Why a file could not be read, in the one line that says it. The rest is a
-- backtrace through this reader, which the person reading the report cannot act
-- on.
reason :: SomeException -> ArtifactUnreadable
reason = ArtifactUnreadable . T.takeWhile (/= '\n') . T.pack . displayException

namesAt :: HieAST a -> Set Text
namesAt ast =
  S.fromList
    [ T.pack (occNameString (nameOccName n))
    | info <- M.elems (getSourcedNodeInfo (sourcedNodeInfo ast)),
      Right n <- M.keys (nodeIdentifiers info)
    ]

-- | The name sets of the nodes that name more than one thing at once, which is
-- what 'compiledModuleGenerated' holds and says why.
--
-- Every node rather than the childless ones: a declaration splice collapses to
-- a leaf and an expression splice keeps children, so asking for leaves found
-- every generated instance and no generated call.
generatedOf :: HieAST a -> [Set Text]
generatedOf ast =
  [names | let { names = namesAt ast }, S.size names > 1] ++ concatMap generatedOf (nodeChildren ast)

-- | One module's @.hi@ interface, as the compiler wrote it.
newtype CompiledInterface = CompiledInterface
  { unCompiledInterface :: ModIface
  }

-- | Read one @.hi@ interface, or say why it could not be read, and throw for a
-- file that is not there, as 'readCompiledModule' does.
--
-- A generic platform, no ways and an ignored way tag, because nothing read out
-- of an interface here depends on the flavour of the build.
readCompiledInterface :: Path Abs File -> IO (Either ArtifactUnreadable CompiledInterface)
readCompiledInterface path = do
  result <- tryJust unlessAbsent $ do
    cache <- initNameCache 'z' []
    iface <- CompiledInterface <$> readBinIface profile cache IgnoreHiWay QuietBinIFace (toFilePath path)
    -- Forced inside the catch, for the reason the .hie read is.
    _ <- evaluate (length (compiledInterfaceInstances iface))
    pure iface
  pure $ case result of
    Left e -> Left (reason e)
    Right iface -> Right iface
  where
    profile =
      Profile
        { profilePlatform = genericPlatform,
          profileWays = mempty
        }

-- | One instance a module declares, however it came to declare it.
--
-- An interface records what a module defines whether it was written, derived or
-- spliced, and records them the same way, which is what makes a splice
-- answerable.
--
-- The type is the head's constructor and nothing else: @GenValid (Set Int)@ is
-- an instance for @Set@, which is the lossiness
-- 'Hopinion.Facts.Name.TypeHead' has on the source side and for its reason.
data DeclaredInstance = DeclaredInstance
  { declaredInstanceClass :: !Text,
    -- | The module that defines the class, which tells two classes of one name
    -- apart.
    declaredInstanceClassModule :: !Text,
    declaredInstanceType :: !Text
  }
  deriving (Show, Eq)

-- | Every instance one module declares whose head is a type constructor.
compiledInterfaceInstances :: CompiledInterface -> [DeclaredInstance]
compiledInterfaceInstances = mapMaybe declaredInstanceOf . mi_insts . unCompiledInterface

-- | An instance whose head is not a type constructor is not one an obligation
-- can be about, since there is no type to write @genValidSpec \@T@ at.
--
-- The last head type rather than the first: an interface records the invisible
-- arguments too, so a poly-kinded class has its kind in front and arrives as
-- @[TYPE, Widget]@ where an ordinary one is @[Written]@. Measured, not read
-- from the manual.
--
-- A class is a top-level name, so it always has a module, and an instance
-- whose class has none is not one an interface can record.
declaredInstanceOf :: IfaceClsInst -> Maybe DeclaredInstance
declaredInstanceOf inst = case (reverse (ifInstTys inst), nameModule_maybe (ifInstCls inst)) of
  (Just tycon : _, Just classModule) ->
    Just
      DeclaredInstance
        { declaredInstanceClass = T.pack (occNameString (nameOccName (ifInstCls inst))),
          declaredInstanceClassModule = T.pack (moduleNameString (moduleName classModule)),
          declaredInstanceType = T.pack (occNameString (nameOccName (ifaceTyConName tycon)))
        }
  _ -> Nothing
