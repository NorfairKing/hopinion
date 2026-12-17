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
import qualified Data.Map as M
import Data.Maybe (catMaybes, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Package.NoPartialDivision.Extract
import Hopinion.Check.Package.NoPartialDivision.Fact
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
    compiledModuleArgumentsAt,
    compiledModuleEvidenceAt,
    compiledModuleNamesAt,
    compiledModuleOperandsAt,
  )
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- One row per use spelled like a partial division function, and one per
-- integer literal, with what it would do as a divisor, in each module that has
-- such a use.
-- Which function a use is, and which expression is its divisor, is answered
-- from the module's @.hie@ file, which the module phase does not have.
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
    literal DivisorLiteral
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoPartialDivision",
      ruleText = "Give div, mod, quot, rem, divMod and quotRem a literal divisor, not 0 or -1.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = noPartialDivisionMigration,
              packageCheckCarry = ModuleCarryOverNodes carry,
              packageCheckFindings = findings
            }
    }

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

-- | Every use the compiler says is of base's partial division, rather than of
-- another function by the same name such as an HTML combinator, and whose
-- divisor the compiler says is not a safe literal.
--
-- Base's are defined in ghc-internal, which is where a compiler that can read
-- these @.hie@ files puts them.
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
  let judge :: DivisionSiteRow -> IO (Maybe Finding)
      judge r = do
        let file = unStoredPath (divisionSiteRowFile r)
        c <- compiledModuleOf file compiled
        pure $ do
          function <- divisionFunctionNamed (divisionSiteRowFunction r)
          let range = sourceRangeOfSpan (divisionSiteRowSpan r)
          let isBase :: ResolvedName -> Bool
              isBase n =
                resolvedNameName n == divisionFunctionName function
                  && resolvedNameModule n == "GHC.Internal.Real"
          let divisorRange = case divisionSiteRowForm r of
                DivisionFormPrefix -> listToMaybe (drop 1 (compiledModuleArgumentsAt c range))
                DivisionFormOperator -> operandsRight (compiledModuleOperandsAt c range)
          if any isBase (compiledModuleNamesAt c range)
            then do
              divisor <- divisorOf (M.findWithDefault [] file literals) divisorRange
              pure
                ( findingFor
                    r
                    Division
                      { divisionFunction = function,
                        divisionForm = divisionSiteRowForm r,
                        divisionType = divisionTypeAt c range,
                        divisionDivisor = divisor
                      }
                )
            else Nothing
  judged <- liftIO (traverse judge rows)
  pure (findingsResult (catMaybes judged))

-- | One use of base's partial division, as far as what to do about it
-- depends on.
data Division = Division
  { divisionFunction :: !DivisionFunction,
    divisionForm :: !DivisionForm,
    divisionType :: !DivisionType,
    divisionDivisor :: !Divisor
  }

-- | The type a division is at, as far as this rule can tell.
data DivisionType
  = -- | One of base's integer types, which the rule knows the values of.
    DivisionTypeBase !String !IntegerKind
  | -- | A type the rule can name and does not know the values of, such as one
    -- of the project's own.
    DivisionTypeOther !String
  | -- | A type the code is polymorphic in, whose instance its caller hands
    -- over.
    DivisionTypePolymorphic
  | -- | A type the rule cannot name, such as one applied to a type variable.
    DivisionTypeUnnamed
  deriving (Eq)

-- | Which divisors make division at one of base's integer types fail.
data IntegerKind
  = -- | Zero, and minus one for the least value.
    IntegerKindBoundedSigned
  | -- | Zero only.
    IntegerKindUnboundedSigned
  | -- | Zero only, and minus one is not a value at all.
    IntegerKindUnsigned
  deriving (Eq)

-- | What a division's divisor is, where it is not a safe literal.
data Divisor
  = -- | Not written as the function's own argument or the operator's own
    -- operand, such as in a left section or through @$@, so the rule cannot
    -- see it.
    DivisorUnwritten
  | -- | An expression other than an integer literal.
    DivisorExpression
  | DivisorZero
  | DivisorMinusOne

-- | What the divisor at this range is, or Nothing when it is a safe literal.
divisorOf :: [(SourceRange, DivisorLiteral)] -> Maybe SourceRange -> Maybe Divisor
divisorOf literals = \case
  Nothing -> Just DivisorUnwritten
  Just range -> case lookup range literals of
    Nothing -> Just DivisorExpression
    Just DivisorLiteralSafe -> Nothing
    Just DivisorLiteralZero -> Just DivisorZero
    Just DivisorLiteralMinusOne -> Just DivisorMinusOne

-- | The type the compiler handed over an instance of @Integral@ for, at the
-- division written at this range.
--
-- By the instance where it is one of base's, because the instance has one
-- name where a @.hie@ file can write the type as any synonym of it.
divisionTypeAt :: CompiledModule -> SourceRange -> DivisionType
divisionTypeAt c range =
  let typeOf :: EvidenceUse -> DivisionType
      typeOf use = case evidenceUseInstance use of
        Nothing -> DivisionTypePolymorphic
        Just inst ->
          let baseName = T.unpack <$> T.stripPrefix "$fIntegral" (resolvedNameName inst)
              fromBase = resolvedNameModule inst `elem` ["GHC.Internal.Real", "GHC.Internal.Int", "GHC.Internal.Word"]
           in case baseName >>= \name -> (,) name <$> integerKindOf name of
                Just (name, kind) | fromBase -> DivisionTypeBase name kind
                _ -> maybe DivisionTypeUnnamed DivisionTypeOther (evidenceUseType use >>= appliedTypeName)
   in case nub [typeOf use | use <- compiledModuleEvidenceAt c range, typeConstructorName (evidenceUseClass use) == "Integral"] of
        [t] -> t
        _ -> DivisionTypeUnnamed

-- | A type as code would write it, when every part of it has a name.
appliedTypeName :: AppliedType -> Maybe String
appliedTypeName at = do
  arguments <- sequence (appliedTypeArguments at)
  let names = map (T.unpack . typeConstructorName) (appliedTypeConstructor at : arguments)
  pure (unwords names)

integerKindOf :: String -> Maybe IntegerKind
integerKindOf = \case
  "Int" -> Just IntegerKindBoundedSigned
  "Int8" -> Just IntegerKindBoundedSigned
  "Int16" -> Just IntegerKindBoundedSigned
  "Int32" -> Just IntegerKindBoundedSigned
  "Int64" -> Just IntegerKindBoundedSigned
  "Integer" -> Just IntegerKindUnboundedSigned
  "Word" -> Just IntegerKindUnsigned
  "Word8" -> Just IntegerKindUnsigned
  "Word16" -> Just IntegerKindUnsigned
  "Word32" -> Just IntegerKindUnsigned
  "Word64" -> Just IntegerKindUnsigned
  "Natural" -> Just IntegerKindUnsigned
  _ -> Nothing

findingFor :: DivisionSiteRow -> Division -> Finding
findingFor r division =
  let ref = divisionSiteRowModuleRef r
   in Finding
        { findingRule = ruleId rule,
          findingFix = nonEmptyText (T.pack (intercalate "\n" (fixFor division))),
          findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (divisionSiteRowDecl r),
          findingSpan = divisionSiteRowSpan r,
          findingMessage =
            T.pack
              ( unwords
                  [ T.unpack (divisionSiteRowFunction r),
                    "by a divisor that is not an integer literal other than 0 and -1."
                  ]
              )
        }

-- | The instructions for one division, one sentence per line.
fixFor :: Division -> [String]
fixFor division =
  let function = divisionFunction division
      name = code (T.unpack (divisionFunctionName function))
   in case divisionDivisor division of
        DivisorExpression -> totalFix division
        DivisorUnwritten -> case totalFix division of
          first : rest ->
            unwords
              [ "If the divisor is an integer literal other than 0 and -1, write it as",
                case divisionForm division of
                  DivisionFormPrefix -> "the second argument of"
                  DivisionFormOperator -> "the right operand of",
                concat [name, "."]
              ]
              : unwords ["Otherwise,", lowerFirst first]
              : rest
          [] -> []
        DivisorZero -> [unwords ["Replace the divisor 0 with the divisor that was meant, because", name, "by 0 always throws."]]
        DivisorMinusOne -> [minusOneFix function (divisionType division)]

-- | The instructions for dividing through a total function instead.
totalFix :: Division -> [String]
totalFix division =
  let function = divisionFunction division
      name = code (T.unpack (divisionFunctionName function))
      suppress = "Do not suppress this finding here: suppress it only inside that function, with the divisors it rules out as the reason."
      replaceWith :: String -> String -> [String]
      replaceWith typeName returnsNothing =
        [ unwords
            [ "Replace",
              name,
              "with a total function",
              concat [code (totalSignature function typeName), ","],
              "defined once, that returns",
              code "Nothing",
              concat [returnsNothing, ","],
              "and handle its",
              code "Nothing",
              "at each call."
            ],
          suppress
        ]
   in case divisionType division of
        DivisionTypeBase typeName kind ->
          replaceWith typeName $
            if overflowsAtMinusOne function
              then case kind of
                IntegerKindBoundedSigned -> unwords ["when the divisor is 0 or when", code "minBound", "is divided by -1"]
                IntegerKindUnboundedSigned -> "when the divisor is 0"
                IntegerKindUnsigned -> "when the divisor is 0"
              else "when the divisor is 0"
        DivisionTypeOther typeName ->
          replaceWith typeName (unwords ["for every divisor at which", name, "throws at", concat [code typeName, ","], "0 included"])
        DivisionTypePolymorphic ->
          [ unwords
              [ "Move this use of",
                name,
                "to code where its type is known, or have the caller pass in a total division function that returns",
                concat [code "Maybe", "."]
              ]
          ]
        DivisionTypeUnnamed ->
          [ unwords
              [ "Replace",
                name,
                "with a total function of the project's own for this type, defined once, that returns",
                code "Nothing",
                "for every divisor at which",
                name,
                "throws, 0 included, and handle its",
                code "Nothing",
                "at each call."
              ],
            suppress
          ]

-- | The instruction for a division by the literal -1.
minusOneFix :: DivisionFunction -> DivisionType -> String
minusOneFix function atType =
  let name = code (T.unpack (divisionFunctionName function))
      replacement :: String
      replacement = case function of
        DivisionFunctionDiv -> code "negate"
        DivisionFunctionQuot -> code "negate"
        DivisionFunctionDivMod -> unwords ["the negated dividend paired with", code "0"]
        DivisionFunctionQuotRem -> unwords ["the negated dividend paired with", code "0"]
        DivisionFunctionMod -> code "0"
        DivisionFunctionRem -> code "0"
      replacedBy :: String -> String
      replacedBy rest = unwords ["Replace this use of", name, "with", concat [replacement, ","], rest]
      exact :: String
      exact = replacedBy "which is what it gives for a divisor of -1."
      unknownBounds :: String
      unknownBounds =
        if overflowsAtMinusOne function
          then replacedBy "and if the type is bounded, handle its least value before it, whose negation does not fit."
          else exact
   in case atType of
        DivisionTypeBase typeName kind -> case kind of
          IntegerKindUnsigned ->
            unwords ["Replace the divisor -1 with the divisor that was meant, because", code typeName, "has no -1."]
          IntegerKindBoundedSigned ->
            if overflowsAtMinusOne function
              then replacedBy (unwords ["and handle", code "minBound", "before it, whose negation does not fit."])
              else exact
          IntegerKindUnboundedSigned -> exact
        DivisionTypeOther _ -> unknownBounds
        DivisionTypePolymorphic -> unknownBounds
        DivisionTypeUnnamed -> unknownBounds

-- | Whether the function overflows when the least value of a bounded signed
-- type is divided by -1, where the remainders alone give 0.
overflowsAtMinusOne :: DivisionFunction -> Bool
overflowsAtMinusOne = \case
  DivisionFunctionDiv -> True
  DivisionFunctionQuot -> True
  DivisionFunctionDivMod -> True
  DivisionFunctionQuotRem -> True
  DivisionFunctionMod -> False
  DivisionFunctionRem -> False

-- | The signature of the total function to divide through at one type, named
-- after the function and the type: @safeDivInt :: Int -> Int -> Maybe Int@.
totalSignature :: DivisionFunction -> String -> String
totalSignature function typeName =
  let capitalised = case function of
        DivisionFunctionDiv -> "Div"
        DivisionFunctionMod -> "Mod"
        DivisionFunctionQuot -> "Quot"
        DivisionFunctionRem -> "Rem"
        DivisionFunctionDivMod -> "DivMod"
        DivisionFunctionQuotRem -> "QuotRem"
      single = parenthesisedType typeName
      result = case function of
        DivisionFunctionDiv -> single
        DivisionFunctionMod -> single
        DivisionFunctionQuot -> single
        DivisionFunctionRem -> single
        DivisionFunctionDivMod -> concat ["(", typeName, ", ", typeName, ")"]
        DivisionFunctionQuotRem -> concat ["(", typeName, ", ", typeName, ")"]
   in unwords [concat ["safe", capitalised, filter (/= ' ') typeName], "::", typeName, "->", typeName, "->", "Maybe", result]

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
