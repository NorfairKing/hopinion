{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Hopinion.Check.Package.NoPartialDivision.Rule (rule) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Char (toLower)
import Data.List (intercalate, nub)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Maybe (catMaybes, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import GHC.Hs (GhcPs, HsBind, LHsExpr)
import Hopinion.Check.Package.NoPartialDivision.Extract
import Hopinion.Check.Package.NoPartialDivision.Fact
import Hopinion.Check.Package.NoPartialDivision.Integer
import Hopinion.Compiled (CompiledModules, compiledModuleOf, sourceRangeOfSpan)
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression (nonEmptyText)
import Hopinion.Hie
  ( AppliedType (..),
    CompiledModule,
    EvidenceUse (..),
    Operands (..),
    ResolvedName (..),
    SourceRange,
    TypeConstructor (..),
    VariableReference (..),
    compiledModuleArgumentsAt,
    compiledModuleEvidenceAt,
    compiledModuleName,
    compiledModuleNamesAt,
    compiledModuleOperandsAt,
    compiledModuleVariableAt,
  )
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store
import Path (File, Path, Rel)

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- One row per use spelled like a partial division function, and one per
-- divisor written in numeric literals alone, with what it is, in each module that has
-- such a use.
-- One row per binding a divisor can be the name of, in every module, since
-- a divisor can name one of another module, and one per variable it
-- multiplies by.
-- Which function a use is, which expression is its divisor, and what a
-- variable refers to, is answered from the module's @.hie@ file, which the
-- module phase does not have.
share
  [mkPersist sqlSettings, mkMigrate "noPartialDivisionMigration"]
  [persistLowerCase|
DivisionSiteRow
    package PackageName
    moduleRef ModuleRef
    file StoredPath
    function Text
    span Span
    form DivisionForm
    decl DeclName Maybe
    deriving Show Eq

DivisorLiteralRow
    package PackageName
    file StoredPath
    span Span
    literal LiteralDivisor
    deriving Show Eq

DivisorBindingRow
    package PackageName
    moduleKey ModuleKey
    file StoredPath
    name Text
    span Span
    scope BindingScope
    literals LiteralProduct
    deriving Show Eq

DivisorBindingVariableRow
    package PackageName
    file StoredPath
    binding Span
    span Span
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoPartialDivision",
      ruleText = "Give partial division a literal divisor it accepts, and ^ a power of 0 or more.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = noPartialDivisionMigration,
              packageCheckCarry = ModuleCarryBoth (ModuleCarryOverNodes carry) (ModuleCarryOverNodes carryBindings),
              packageCheckFindings = findings
            }
    }

carryBindings :: PackageName -> ModuleContext -> ParsedModule -> [HsBind GhcPs] -> Carry
carryBindings pkg ctx parsed binds = do
  let file = StoredPath (moduleContextPath ctx)
  let bindings = divisorBindingsOf ctx parsed binds
  mapM_
    insert_
    [ DivisorBindingRow
        { divisorBindingRowPackage = pkg,
          divisorBindingRowModuleKey = moduleContextModule ctx,
          divisorBindingRowFile = file,
          divisorBindingRowName = divisorBindingName b,
          divisorBindingRowSpan = divisorBindingSpan b,
          divisorBindingRowScope = divisorBindingScope b,
          divisorBindingRowLiterals = divisorBindingLiterals b
        }
    | b <- bindings
    ]
  mapM_
    insert_
    [ DivisorBindingVariableRow
        { divisorBindingVariableRowPackage = pkg,
          divisorBindingVariableRowFile = file,
          divisorBindingVariableRowBinding = divisorBindingSpan b,
          divisorBindingVariableRowSpan = v
        }
    | b <- bindings,
      v <- divisorBindingVariables b
    ]

carry :: PackageName -> ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> Carry
carry pkg ctx _ exprs = do
  let file = StoredPath (moduleContextPath ctx)
  let sites = divisionSitesOf ctx exprs
  unless (null sites) $ do
    mapM_
      insert_
      [ DivisionSiteRow
          { divisionSiteRowPackage = pkg,
            divisionSiteRowModuleRef = moduleContextRef ctx,
            divisionSiteRowFile = file,
            divisionSiteRowFunction = divisionSiteFunction s,
            divisionSiteRowSpan = divisionSiteSpan s,
            divisionSiteRowForm = divisionSiteForm s,
            divisionSiteRowDecl = divisionSiteDecl s
          }
      | s <- sites
      ]
    mapM_
      insert_
      [ DivisorLiteralRow
          { divisorLiteralRowPackage = pkg,
            divisorLiteralRowFile = file,
            divisorLiteralRowSpan = sp,
            divisorLiteralRowLiteral = literal
          }
      | (sp, literal) <- divisorLiteralsOf ctx exprs
      ]

-- | Every use the compiler says is of one of base's partial functions, rather
-- than of another function by the same name such as an HTML combinator, at a
-- type where it can throw, and whose divisor or exponent the compiler says is
-- not a literal it accepts.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg compiled = do
  rows <-
    map entityVal
      <$> select
        ( do
            r <- from (table @DivisionSiteRow)
            where_ (r ^. DivisionSiteRowPackage ==. val pkg)
            orderBy [asc (r ^. DivisionSiteRowModuleRef), asc (r ^. DivisionSiteRowId)]
            pure r
        )
  literalRows <-
    map entityVal
      <$> select
        ( do
            l <- from (table @DivisorLiteralRow)
            where_ (l ^. DivisorLiteralRowPackage ==. val pkg)
            pure l
        )
  let literals =
        M.fromListWith
          (++)
          [ ( unStoredPath (divisorLiteralRowFile l),
              [(sourceRangeOfSpan (divisorLiteralRowSpan l), divisorLiteralRowLiteral l)]
            )
          | l <- literalRows
          ]
  bindingRows <-
    map entityVal
      <$> select
        ( do
            b <- from (table @DivisorBindingRow)
            where_ (b ^. DivisorBindingRowPackage ==. val pkg)
            pure b
        )
  variableRows <-
    map entityVal
      <$> select
        ( do
            v <- from (table @DivisorBindingVariableRow)
            where_ (v ^. DivisorBindingVariableRowPackage ==. val pkg)
            orderBy [asc (v ^. DivisorBindingVariableRowId)]
            pure v
        )
  let bindings = bindingsOf bindingRows variableRows
  let judge :: DivisionSiteRow -> IO (Maybe Finding)
      judge r = do
        let file = unStoredPath (divisionSiteRowFile r)
        c <- compiledModuleOf file compiled
        case divisionFunctionNamed (divisionSiteRowFunction r) of
          Nothing -> pure Nothing
          Just function -> do
            let range = sourceRangeOfSpan (divisionSiteRowSpan r)
            let base :: ResolvedName
                base =
                  ResolvedName
                    { resolvedNameModule = definingModule function,
                      resolvedNameName = divisionFunctionName function
                    }
            let divisorRange = case divisionSiteRowForm r of
                  DivisionFormPrefix ->
                    listToMaybe (drop (argumentIndex (argumentPosition function)) (compiledModuleArgumentsAt c range))
                  DivisionFormOperator -> operandsRight (compiledModuleOperandsAt c range)
            let atType = divisionTypeAt (divisorClass function) c range
            if elem base (compiledModuleNamesAt c range) && throwsAt function atType c range
              then do
                bound <-
                  maybe
                    (pure Nothing)
                    (bindingValue compiled bindings [])
                    (divisorRange >>= compiledModuleVariableAt c >>= bindingReferredTo bindings file c)
                pure $ do
                  divisor <- divisorOf function atType (M.findWithDefault [] file literals) bound divisorRange
                  pure
                    ( findingFor
                        r
                        Division
                          { divisionFunction = function,
                            divisionForm = divisionSiteRowForm r,
                            divisionType = atType,
                            divisionQuotientType = divisionTypeAt "Integral" c range,
                            divisionDivisor = divisor
                          }
                    )
              else pure Nothing
  judged <- liftIO (traverse judge rows)
  pure (findingsResult (catMaybes judged))

-- | A binding a divisor can be the name of, as far as working out its value
-- goes.
data Binding = Binding
  { bindingFile :: !(Path Rel File),
    bindingSpan :: !Span,
    bindingLiterals :: !LiteralProduct,
    -- | Where each variable it multiplies by is written.
    bindingVariables :: ![SourceRange]
  }

-- | Every binding a divisor can be the name of, by how the compiler refers to
-- it: a local one by the file it is in and where it is bound, and one of a
-- module's declarations by that module's name and its own.
data Bindings = Bindings
  { bindingsLocal :: !(M.Map (Path Rel File) [(SourceRange, Binding)]),
    bindingsTopLevel :: !(M.Map (Text, Text) [Binding])
  }

bindingsOf :: [DivisorBindingRow] -> [DivisorBindingVariableRow] -> Bindings
bindingsOf bindingRows variableRows =
  let variables :: M.Map (Path Rel File, Span) [SourceRange]
      variables =
        M.fromListWith
          (flip (++))
          [ ( (unStoredPath (divisorBindingVariableRowFile v), divisorBindingVariableRowBinding v),
              [sourceRangeOfSpan (divisorBindingVariableRowSpan v)]
            )
          | v <- variableRows
          ]
      bindingOf :: DivisorBindingRow -> Binding
      bindingOf b =
        let file = unStoredPath (divisorBindingRowFile b)
         in Binding
              { bindingFile = file,
                bindingSpan = divisorBindingRowSpan b,
                bindingLiterals = divisorBindingRowLiterals b,
                bindingVariables = M.findWithDefault [] (file, divisorBindingRowSpan b) variables
              }
   in Bindings
        { bindingsLocal =
            M.fromListWith
              (++)
              [ (bindingFile binding, [(sourceRangeOfSpan (bindingSpan binding), binding)])
              | b <- bindingRows,
                case divisorBindingRowScope b of
                  BindingScopeLocal -> True
                  BindingScopeTopLevel -> False,
                let binding = bindingOf b
              ],
          bindingsTopLevel =
            M.fromListWith
              (++)
              [ ((unModuleKey (divisorBindingRowModuleKey b), divisorBindingRowName b), [bindingOf b])
              | b <- bindingRows,
                case divisorBindingRowScope b of
                  BindingScopeTopLevel -> True
                  BindingScopeLocal -> False
              ]
        }

-- | The binding a variable in this module refers to, when it is one a divisor
-- can be the name of.
--
-- A declaration of the module itself is the one in its own file, since no
-- module can import one of its own name.
-- One of another module has to be in one file of the package, since two
-- components can each have a module of that name.
bindingReferredTo :: Bindings -> Path Rel File -> CompiledModule -> VariableReference -> Maybe Binding
bindingReferredTo bindings file c = \case
  VariableReferenceLocal range -> lookup range (M.findWithDefault [] file (bindingsLocal bindings))
  VariableReferenceDefined name ->
    let candidates :: [Binding]
        candidates = M.findWithDefault [] (resolvedNameModule name, resolvedNameName name) (bindingsTopLevel bindings)
        inScope :: [Binding]
        inScope =
          if resolvedNameModule name == compiledModuleName c
            then filter ((== file) . bindingFile) candidates
            else candidates
     in case nub (map bindingFile inScope) of
          [_] -> listToMaybe inScope
          _ -> Nothing

-- | The value of a binding, or Nothing when a variable in it refers to
-- anything but such a binding, or to one it is part of the value of.
bindingValue :: CompiledModules -> Bindings -> [Binding] -> Binding -> IO (Maybe LiteralProduct)
bindingValue compiled bindings enclosing b =
  let sameBinding :: Binding -> Bool
      sameBinding other = bindingFile other == bindingFile b && bindingSpan other == bindingSpan b
   in if any sameBinding enclosing
        then pure Nothing
        else do
          c <- compiledModuleOf (bindingFile b) compiled
          let valueOf :: SourceRange -> IO (Maybe LiteralProduct)
              valueOf range =
                maybe
                  (pure Nothing)
                  (bindingValue compiled bindings (b : enclosing))
                  (compiledModuleVariableAt c range >>= bindingReferredTo bindings (bindingFile b) c)
          values <- traverse valueOf (bindingVariables b)
          pure (foldl' multiplied (bindingLiterals b) <$> sequence values)

-- | The module that defines the function, as a compiler that can read these
-- @.hie@ files names it: most of base is defined in ghc-internal there.
definingModule :: DivisionFunction -> Text
definingModule = \case
  DivisionFunctionInteger _ -> "GHC.Internal.Real"
  DivisionFunctionNonzero division -> case division of
    NonzeroDivisionRatio -> "GHC.Internal.Real"
    NonzeroDivisionDivide -> "GHC.Internal.Real"
    NonzeroDivisionRecip -> "GHC.Internal.Real"
    NonzeroDivisionFixedDiv -> "Data.Fixed"
    NonzeroDivisionFixedMod -> "Data.Fixed"
    NonzeroDivisionFixedDivMod -> "Data.Fixed"
  DivisionFunctionPower -> "GHC.Internal.Real"

-- | Which argument of a function written prefix it throws on.
data ArgumentPosition
  = ArgumentPositionOnly
  | ArgumentPositionSecond

argumentPosition :: DivisionFunction -> ArgumentPosition
argumentPosition = \case
  DivisionFunctionInteger _ -> ArgumentPositionSecond
  DivisionFunctionNonzero division -> case division of
    NonzeroDivisionRatio -> ArgumentPositionSecond
    NonzeroDivisionDivide -> ArgumentPositionSecond
    NonzeroDivisionRecip -> ArgumentPositionOnly
    NonzeroDivisionFixedDiv -> ArgumentPositionSecond
    NonzeroDivisionFixedMod -> ArgumentPositionSecond
    NonzeroDivisionFixedDivMod -> ArgumentPositionSecond
  DivisionFunctionPower -> ArgumentPositionSecond

-- | How many arguments are written before it.
argumentIndex :: ArgumentPosition -> Int
argumentIndex = \case
  ArgumentPositionOnly -> 0
  ArgumentPositionSecond -> 1

-- | The class the compiler hands over an instance of for the type of the
-- argument the function throws on.
divisorClass :: DivisionFunction -> Text
divisorClass = \case
  DivisionFunctionInteger _ -> "Integral"
  DivisionFunctionNonzero division -> case division of
    NonzeroDivisionRatio -> "Integral"
    NonzeroDivisionDivide -> "Fractional"
    NonzeroDivisionRecip -> "Fractional"
    NonzeroDivisionFixedDiv -> "Real"
    NonzeroDivisionFixedMod -> "Real"
    NonzeroDivisionFixedDivMod -> "Real"
  DivisionFunctionPower -> "Integral"

-- | Whether the function can throw at the type the compiler used it at.
--
-- Division at 'Double' and 'Float' gives an infinity rather than throwing, so
-- @/@ and @recip@ only count at 'Ratio', told apart by its instance.
-- An exponent of an unsigned type is never negative.
throwsAt :: DivisionFunction -> DivisionType -> CompiledModule -> SourceRange -> Bool
throwsAt function atType c range =
  let atRatio :: Bool
      atRatio =
        any
          (\use -> evidenceUseInstance use == Just ratioFractional)
          (compiledModuleEvidenceAt c range)
   in case function of
        DivisionFunctionInteger _ -> True
        DivisionFunctionNonzero division -> case division of
          NonzeroDivisionRatio -> True
          NonzeroDivisionDivide -> atRatio
          NonzeroDivisionRecip -> atRatio
          NonzeroDivisionFixedDiv -> True
          NonzeroDivisionFixedMod -> True
          NonzeroDivisionFixedDivMod -> True
        DivisionFunctionPower -> case atType of
          DivisionTypeBase _ kind -> case kind of
            IntegerKindBoundedSigned _ -> True
            IntegerKindUnboundedSigned -> True
            IntegerKindBoundedUnsigned _ -> False
            IntegerKindUnboundedUnsigned -> False
          DivisionTypeRatio _ _ -> True
          DivisionTypeOther _ -> True
          DivisionTypePolymorphic -> True
          DivisionTypeUnnamed -> True

-- | The instance of 'Fractional' for 'Ratio'.
ratioFractional :: ResolvedName
ratioFractional =
  ResolvedName
    { resolvedNameModule = "GHC.Internal.Real",
      resolvedNameName = "$fFractionalRatio"
    }

-- | One use of one of base's partial functions, as far as what to do about it
-- depends on.
data Division = Division
  { divisionFunction :: !DivisionFunction,
    divisionForm :: !DivisionForm,
    -- | The type of the argument it throws on.
    divisionType :: !DivisionType,
    -- | The integer type it rounds a quotient to, which only Data.Fixed's
    -- divisions have apart from the type they divide.
    divisionQuotientType :: !DivisionType,
    divisionDivisor :: !Divisor
  }

-- | The type a division is at, as far as this rule can tell.
data DivisionType
  = -- | One of base's integer types, which the rule knows the values of.
    DivisionTypeBase !String !IntegerKind
  | -- | 'Ratio' of one of base's integer types, by the name of that type.
    DivisionTypeRatio !String !IntegerKind
  | -- | A type the rule can name and does not know the values of, such as one
    -- of the project's own.
    DivisionTypeOther !String
  | -- | A type the code is polymorphic in, whose instance its caller hands
    -- over.
    DivisionTypePolymorphic
  | -- | A type the rule cannot name, such as one applied to a type variable.
    DivisionTypeUnnamed
  deriving (Eq)

-- | What the argument a use throws on is, where it is not a literal the
-- function accepts.
data Divisor
  = -- | Not written as the function's own argument or the operator's own
    -- operand, such as in a left section or through @$@, so the rule cannot
    -- see it.
    DivisorUnwritten
  | -- | An expression other than numeric literals.
    DivisorExpression
  | DivisorZero !Written
  | DivisorMinusOne !Written
  | -- | A negative value other than an integer -1.
    DivisorNegative !Written

-- | How a divisor the function throws on is written.
data Written
  = WrittenLiteral
  | -- | Something with a value that the function throws on at the type of
    -- this name.
    WrittenValued !Valued !String

-- | What has a value that a divisor is written as.
data Valued
  = ValuedProduct
  | -- | The name of a binding to a product.
    ValuedBinding

-- | What the divisor at this range is, or Nothing when it is written in
-- literals the function accepts, or names a binding to them.
divisorOf :: DivisionFunction -> DivisionType -> [(SourceRange, LiteralDivisor)] -> Maybe LiteralProduct -> Maybe SourceRange -> Maybe Divisor
divisorOf function atType literals bound = \case
  Nothing -> Just DivisorUnwritten
  Just range -> case lookup range literals of
    Just (LiteralDivisorSingle literal) -> literalDivisor function WrittenLiteral literal
    Just (LiteralDivisorProduct p) -> productDivisor function atType ValuedProduct p
    Nothing -> case bound of
      Just p -> productDivisor function atType ValuedBinding p
      Nothing -> Just DivisorExpression

productDivisor :: DivisionFunction -> DivisionType -> Valued -> LiteralProduct -> Maybe Divisor
productDivisor function atType valued = \case
  LiteralProductIntegral n -> integerProductDivisor function atType valued n
  LiteralProductFractional sign -> fractionalProductDivisor function atType valued sign

-- | What a product of integer literals is as the argument the function
-- throws on, or Nothing when the function accepts it.
--
-- At one of base's integer types it is judged as a literal of each value it
-- has there, since a product wraps at a bounded type without a warning, and
-- at 'Ratio' of an unbounded one as a literal of its exact value.
-- At any other type it is judged as an expression, rather than at every value
-- it could wrap to, because that type's own multiplication can make any
-- product 0, as multiplication modulo one of its factors does.
integerProductDivisor :: DivisionFunction -> DivisionType -> Valued -> Integer -> Maybe Divisor
integerProductDivisor function atType valued n = case atType of
  DivisionTypeBase typeName kind ->
    listToMaybe
      ( mapMaybe
          (literalDivisor function (WrittenValued valued typeName) . integerDivisorLiteral)
          (NE.toList (valuesAt kind n))
      )
  DivisionTypeRatio integerType kind ->
    exactRatioDivisor function valued integerType kind (integerDivisorLiteral n)
  DivisionTypeOther _ -> Just DivisorExpression
  DivisionTypePolymorphic -> Just DivisorExpression
  DivisionTypeUnnamed -> Just DivisorExpression

-- | What a product of numeric literals, one of them fractional, is as the
-- argument the function throws on, or Nothing when the function accepts it.
--
-- Only at 'Ratio' of an unbounded integer type, where a product is 0 exactly
-- where a factor is, and is otherwise judged as an expression: a bounded
-- 'Ratio' wraps, and floating point rounds a product of small factors to 0.
fractionalProductDivisor :: DivisionFunction -> DivisionType -> Valued -> Ordering -> Maybe Divisor
fractionalProductDivisor function atType valued sign = case atType of
  DivisionTypeRatio integerType kind ->
    exactRatioDivisor function valued integerType kind (fractionalDivisorLiteral sign)
  DivisionTypeBase _ _ -> Just DivisorExpression
  DivisionTypeOther _ -> Just DivisorExpression
  DivisionTypePolymorphic -> Just DivisorExpression
  DivisionTypeUnnamed -> Just DivisorExpression

-- | What a product with this exact value's answer is at 'Ratio' of an integer
-- type, which holds it exactly only where that type is unbounded.
exactRatioDivisor :: DivisionFunction -> Valued -> String -> IntegerKind -> DivisorLiteral -> Maybe Divisor
exactRatioDivisor function valued integerType kind literal =
  let exact :: Maybe Divisor
      exact = literalDivisor function (WrittenValued valued (ratioTypeName integerType)) literal
   in case kind of
        IntegerKindUnboundedSigned -> exact
        IntegerKindUnboundedUnsigned -> exact
        IntegerKindBoundedSigned _ -> Just DivisorExpression
        IntegerKindBoundedUnsigned _ -> Just DivisorExpression

-- | What a literal, or literals written this way, are as the argument the
-- function throws on, or Nothing when the function accepts them.
literalDivisor :: DivisionFunction -> Written -> DivisorLiteral -> Maybe Divisor
literalDivisor function written literal = case function of
  DivisionFunctionInteger _ -> case literal of
    DivisorLiteralZero -> Just (DivisorZero written)
    DivisorLiteralMinusOne -> Just (DivisorMinusOne written)
    DivisorLiteralNegative -> Nothing
    DivisorLiteralPositive -> Nothing
  DivisionFunctionNonzero _ -> case literal of
    DivisorLiteralZero -> Just (DivisorZero written)
    DivisorLiteralMinusOne -> Nothing
    DivisorLiteralNegative -> Nothing
    DivisorLiteralPositive -> Nothing
  DivisionFunctionPower -> case literal of
    DivisorLiteralZero -> Nothing
    DivisorLiteralMinusOne -> Just (DivisorMinusOne written)
    DivisorLiteralNegative -> Just (DivisorNegative written)
    DivisorLiteralPositive -> Nothing

-- | The type the compiler handed over an instance of this class for, at the
-- use written at this range.
--
-- By the instance where it is one of base's integer types, or 'Ratio' of
-- one, because the instance has one name where a @.hie@ file can write the
-- type as any synonym of it, and writes 'Rational' as 'Ratio' of a variable.
divisionTypeAt :: Text -> CompiledModule -> SourceRange -> DivisionType
divisionTypeAt className c range =
  let typeOf :: EvidenceUse -> DivisionType
      typeOf use = case evidenceUseInstance use of
        Nothing -> DivisionTypePolymorphic
        Just inst
          | inst == ratioFractional -> case evidenceUseBuiltFrom use of
              [integral] -> maybe DivisionTypeUnnamed (uncurry DivisionTypeRatio) (baseIntegerOf "Integral" integral)
              _ -> DivisionTypeUnnamed
          | otherwise -> case baseIntegerOf className inst of
              Just (name, kind) -> DivisionTypeBase name kind
              Nothing -> maybe DivisionTypeUnnamed DivisionTypeOther (evidenceUseType use >>= appliedTypeName)
   in case nub [typeOf use | use <- compiledModuleEvidenceAt c range, typeConstructorName (evidenceUseClass use) == className] of
        [t] -> t
        _ -> DivisionTypeUnnamed

-- | The integer type of base, and which divisors fail at it, that an instance
-- of this class is for.
baseIntegerOf :: Text -> ResolvedName -> Maybe (String, IntegerKind)
baseIntegerOf className inst = do
  name <- T.unpack <$> T.stripPrefix (T.pack (concat ["$f", T.unpack className])) (resolvedNameName inst)
  kind <- integerKindOf name
  if resolvedNameModule inst `elem` ["GHC.Internal.Real", "GHC.Internal.Int", "GHC.Internal.Word"]
    then Just (name, kind)
    else Nothing

-- | 'Ratio' of an integer type, as code would write it.
ratioTypeName :: String -> String
ratioTypeName = \case
  "Integer" -> "Rational"
  integerType -> unwords ["Ratio", integerType]

-- | A type as code would write it, when every part of it has a name.
appliedTypeName :: AppliedType -> Maybe String
appliedTypeName at = do
  arguments <- sequence (appliedTypeArguments at)
  let names = map (T.unpack . typeConstructorName) (appliedTypeConstructor at : arguments)
  pure (unwords names)

-- | The name of a type the rule can name.
typeNameOf :: DivisionType -> Maybe String
typeNameOf = \case
  DivisionTypeBase typeName _ -> Just typeName
  DivisionTypeRatio integerType _ -> Just (ratioTypeName integerType)
  DivisionTypeOther typeName -> Just typeName
  DivisionTypePolymorphic -> Nothing
  DivisionTypeUnnamed -> Nothing

findingFor :: DivisionSiteRow -> Division -> Finding
findingFor r division =
  let ref = divisionSiteRowModuleRef r
      argument = argumentPosition (divisionFunction division)
      notALiteral :: String
      notALiteral = unwords ["a", argumentNoun division, "that is not a literal."]
      valued :: String -> Written -> String
      valued value = \case
        WrittenLiteral -> concat [value, "."]
        WrittenValued how typeName ->
          unwords
            [ case how of
                ValuedProduct -> "a product of literals that"
                ValuedBinding -> "a binding whose value",
              "can be",
              value,
              "at",
              concat [typeName, "."]
            ]
   in Finding
        { findingRule = ruleId rule,
          findingFix = nonEmptyText (T.pack (intercalate "\n" (fixFor division))),
          findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (divisionSiteRowDecl r),
          findingSpan = divisionSiteRowSpan r,
          findingMessage =
            T.pack
              ( unwords
                  [ T.unpack (divisionSiteRowFunction r),
                    case divisionFunction division of
                      DivisionFunctionInteger _ -> "by"
                      DivisionFunctionNonzero _ -> case argument of
                        ArgumentPositionOnly -> "of"
                        ArgumentPositionSecond -> "by"
                      DivisionFunctionPower -> "to",
                    case divisionDivisor division of
                      DivisorUnwritten -> notALiteral
                      DivisorExpression -> notALiteral
                      DivisorZero written -> valued "0" written
                      DivisorMinusOne written -> valued "-1" written
                      DivisorNegative written -> case written of
                        WrittenLiteral -> unwords ["a negative", concat [argumentNoun division, "."]]
                        WrittenValued _ _ -> valued "negative" written
                  ]
              )
        }

-- | What the function calls the argument it throws on.
argumentNoun :: Division -> String
argumentNoun division = case divisionFunction division of
  DivisionFunctionInteger _ -> "divisor"
  DivisionFunctionNonzero _ -> case argumentPosition (divisionFunction division) of
    ArgumentPositionOnly -> "value"
    ArgumentPositionSecond -> "divisor"
  DivisionFunctionPower -> "power"

-- | The instructions for one use, one sentence per line.
fixFor :: Division -> [String]
fixFor division =
  let function = divisionFunction division
      name = code (T.unpack (divisionFunctionName function))
      meant = unwords ["Use the", argumentNoun division, "that was meant."]
      negativePower = unwords ["Use", code "^^", "at a", code "Fractional", "base, or the power that was meant."]
   in case divisionDivisor division of
        DivisorExpression -> totalFix division
        DivisorUnwritten -> case totalFix division of
          first : rest ->
            unwords
              [ "If the",
                argumentNoun division,
                "is a literal",
                concat [acceptedLiterals function, ","],
                "make it",
                case divisionForm division of
                  DivisionFormPrefix -> case argumentPosition function of
                    ArgumentPositionOnly -> "the argument of"
                    ArgumentPositionSecond -> "the second argument of"
                  DivisionFormOperator -> "the right operand of",
                concat [name, "."]
              ]
              : unwords ["Otherwise,", lowerFirst first]
              : rest
          [] -> []
        DivisorZero _ -> [meant]
        DivisorMinusOne _ -> case function of
          DivisionFunctionInteger integerDivision -> [minusOneFix integerDivision (divisionType division)]
          DivisionFunctionNonzero _ -> [meant]
          DivisionFunctionPower -> [negativePower]
        DivisorNegative _ -> case function of
          DivisionFunctionInteger _ -> [meant]
          DivisionFunctionNonzero _ -> [meant]
          DivisionFunctionPower -> [negativePower]

-- | The literals the function accepts, as the end of "a literal".
acceptedLiterals :: DivisionFunction -> String
acceptedLiterals = \case
  DivisionFunctionInteger _ -> "other than 0 and -1"
  DivisionFunctionNonzero _ -> "other than 0"
  DivisionFunctionPower -> "of 0 or more"

-- | The instructions for going through a total function instead.
totalFix :: Division -> [String]
totalFix division =
  let function = divisionFunction division
      name = code (T.unpack (divisionFunctionName function))
      suppress = "Suppress the finding only inside it."
      wherever = unwords ["wherever", name, "throws"]
      replaceWith :: String -> String -> [String]
      replaceWith signature returnsNothing =
        [ unwords
            [ "Use",
              concat [code signature, ","],
              "returning",
              code "Nothing",
              concat [returnsNothing, "."]
            ],
          suppress
        ]
      polymorphic :: [String]
      polymorphic = ["Divide where the type is known, or take a total division function as an argument."]
      unnamed :: [String]
      unnamed =
        [ unwords ["Use a total function for this type, returning", code "Nothing", concat [wherever, "."]],
          suppress
        ]
      nonzero :: NonzeroDivision -> [String]
      nonzero nonzeroDivision =
        maybe
          unnamed
          (`replaceWith` "for 0")
          (nonzeroSignature nonzeroDivision (divisionType division) (divisionQuotientType division))
   in case function of
        DivisionFunctionInteger integerDivision -> case divisionType division of
          DivisionTypeBase typeName kind ->
            replaceWith (integerSignature integerDivision typeName) $
              if overflowsAtMinusOne integerDivision
                then case kind of
                  IntegerKindBoundedSigned _ -> unwords ["for 0 and for", code "minBound", "by -1"]
                  IntegerKindUnboundedSigned -> "for 0"
                  IntegerKindBoundedUnsigned _ -> "for 0"
                  IntegerKindUnboundedUnsigned -> "for 0"
                else "for 0"
          DivisionTypeRatio integerType _ -> replaceWith (integerSignature integerDivision (ratioTypeName integerType)) wherever
          DivisionTypeOther typeName -> replaceWith (integerSignature integerDivision typeName) wherever
          DivisionTypePolymorphic -> polymorphic
          DivisionTypeUnnamed -> unnamed
        DivisionFunctionNonzero nonzeroDivision -> case divisionType division of
          DivisionTypePolymorphic -> polymorphic
          DivisionTypeBase _ _ -> nonzero nonzeroDivision
          DivisionTypeRatio _ _ -> nonzero nonzeroDivision
          DivisionTypeOther _ -> nonzero nonzeroDivision
          DivisionTypeUnnamed -> unnamed
        DivisionFunctionPower ->
          [ unwords ["Take the power as a", concat [code "Natural", "."]],
            unwords ["Or clamp it in one function, as in", concat [code "intPow b e = b ^ max 0 e", ","], "and suppress the finding only inside it."]
          ]

-- | The instruction for an integer division by the literal -1.
minusOneFix :: IntegerDivision -> DivisionType -> String
minusOneFix integerDivision atType =
  let replacement :: String
      replacement = case integerDivision of
        IntegerDivisionDiv -> code "negate"
        IntegerDivisionQuot -> code "negate"
        IntegerDivisionDivMod -> unwords ["the negated dividend paired with", code "0"]
        IntegerDivisionQuotRem -> unwords ["the negated dividend paired with", code "0"]
        IntegerDivisionMod -> code "0"
        IntegerDivisionRem -> code "0"
      replacedBy :: String -> String
      replacedBy rest = concat ["Use ", replacement, rest]
      exact :: String
      exact = replacedBy "."
      unknownBounds :: String
      unknownBounds =
        if overflowsAtMinusOne integerDivision
          then replacedBy ", handling the least value first if the type is bounded."
          else exact
      noMinusOne :: String -> String
      noMinusOne typeName = unwords ["Use the divisor that was meant:", code typeName, "has no -1."]
   in case atType of
        DivisionTypeBase typeName kind -> case kind of
          IntegerKindBoundedUnsigned _ -> noMinusOne typeName
          IntegerKindUnboundedUnsigned -> noMinusOne typeName
          IntegerKindBoundedSigned _ ->
            if overflowsAtMinusOne integerDivision
              then replacedBy (concat [", handling ", code "minBound", " first."])
              else exact
          IntegerKindUnboundedSigned -> exact
        DivisionTypeRatio _ _ -> unknownBounds
        DivisionTypeOther _ -> unknownBounds
        DivisionTypePolymorphic -> unknownBounds
        DivisionTypeUnnamed -> unknownBounds

-- | Whether the division overflows when the least value of a bounded signed
-- type is divided by -1, where the remainders alone give 0.
overflowsAtMinusOne :: IntegerDivision -> Bool
overflowsAtMinusOne = \case
  IntegerDivisionDiv -> True
  IntegerDivisionQuot -> True
  IntegerDivisionDivMod -> True
  IntegerDivisionQuotRem -> True
  IntegerDivisionMod -> False
  IntegerDivisionRem -> False

-- | The signature of the total function to divide through at one integer
-- type: @safeDivInt :: Int -> Int -> Maybe Int@.
integerSignature :: IntegerDivision -> String -> String
integerSignature integerDivision typeName =
  let single = parenthesisedType typeName
      pair = concat ["(", typeName, ", ", typeName, ")"]
   in case integerDivision of
        IntegerDivisionDiv -> safeSignature "Div" typeName [typeName, typeName] single
        IntegerDivisionMod -> safeSignature "Mod" typeName [typeName, typeName] single
        IntegerDivisionQuot -> safeSignature "Quot" typeName [typeName, typeName] single
        IntegerDivisionRem -> safeSignature "Rem" typeName [typeName, typeName] single
        IntegerDivisionDivMod -> safeSignature "DivMod" typeName [typeName, typeName] pair
        IntegerDivisionQuotRem -> safeSignature "QuotRem" typeName [typeName, typeName] pair

-- | The signature of the total function to divide through, where the rule can
-- name every type in it: @safeMod'Double :: Double -> Double -> Maybe Double@.
nonzeroSignature :: NonzeroDivision -> DivisionType -> DivisionType -> Maybe String
nonzeroSignature nonzeroDivision atType quotientType = do
  typeName <- typeNameOf atType
  let single = parenthesisedType typeName
  case nonzeroDivision of
    NonzeroDivisionRatio ->
      Just (safeSignature "Ratio" typeName [typeName, typeName] (parenthesisedType (ratioTypeName typeName)))
    NonzeroDivisionDivide -> Just (safeSignature "Divide" typeName [typeName, typeName] single)
    NonzeroDivisionRecip -> Just (safeSignature "Recip" typeName [typeName] single)
    NonzeroDivisionFixedDiv -> do
      quotient <- typeNameOf quotientType
      Just (safeSignature "Div'" typeName [typeName, typeName] (parenthesisedType quotient))
    NonzeroDivisionFixedMod -> Just (safeSignature "Mod'" typeName [typeName, typeName] single)
    NonzeroDivisionFixedDivMod -> do
      quotient <- typeNameOf quotientType
      Just (safeSignature "DivMod'" typeName [typeName, typeName] (concat ["(", quotient, ", ", typeName, ")"]))

-- | A total function's signature, named after the function it replaces and
-- the type it divides at, returning its result in a 'Maybe'.
safeSignature :: String -> String -> [String] -> String -> String
safeSignature capitalised typeName arguments result =
  unwords
    [ concat ["safe", capitalised, filter (/= ' ') typeName],
      "::",
      intercalate " -> " (arguments ++ [unwords ["Maybe", result]])
    ]

-- | A type in parentheses where it is applied to arguments.
parenthesisedType :: String -> String
parenthesisedType typeName =
  if ' ' `elem` typeName
    then concat ["(", typeName, ")"]
    else typeName

lowerFirst :: String -> String
lowerFirst = \case
  first : rest -> toLower first : rest
  [] -> []

-- | Code in an instruction, quoted the way the rule's fix quotes it.
code :: String -> String
code s = concat ["`", s, "`"]
