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

module Hopinion.Check.Package.NoNarrowingConversion.Rule (rule) where

import Control.Monad.IO.Class (liftIO)
import Data.Char (toLower)
import Data.List (nub, stripPrefix)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Package.NoNarrowingConversion.Extract
import Hopinion.Check.Package.NoNarrowingConversion.Fact
import Hopinion.Check.Package.NoNarrowingConversion.Representation
import Hopinion.Compiled (CompiledModules, compiledModuleOf, sourceRangeOfSpan)
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression (nonEmptyText)
import Hopinion.Hie
  ( AppliedType (..),
    CompiledModule,
    EvidenceUse (..),
    ResolvedName (..),
    SourceRange,
    TypeConstructor (..),
    compiledModuleEvidenceAt,
    compiledModuleNamesAt,
  )
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

-- | This rule's table, defined here because this rule is the only thing that
-- writes it and the only thing that reads it.
--
-- One row per use of a conversion function by name.
-- Which function the name is, and which instances it was used at, are
-- answered from the module's @.hie@ file, which the module phase does not
-- have.
share
  [mkPersist sqlSettings, mkMigrate "noNarrowingConversionMigration"]
  [persistLowerCase|
ConversionSite
    package PackageName
    moduleRef ModuleRef
    file StoredPath
    function Text
    span Span
    decl DeclName Maybe
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoNarrowingConversion",
      ruleText = "Convert numbers only to a type that holds every value of the source.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = noNarrowingConversionMigration,
              packageCheckCarry = ModuleCarryOverNodes carry,
              packageCheckFindings = findings
            }
    }

carry :: PackageName -> ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> Carry
carry pkg ctx _ exprs =
  mapM_
    insert_
    [ ConversionSite
        { conversionSitePackage = pkg,
          conversionSiteModuleRef = moduleContextRef ctx,
          conversionSiteFile = StoredPath (moduleContextPath ctx),
          conversionSiteFunction = conversionFunctionName (conversionFunction c),
          conversionSiteSpan = conversionSpan c,
          conversionSiteDecl = conversionDecl c
        }
    | c <- conversionsOf ctx exprs
    ]

-- | Every use of base's conversion functions at types the rule cannot show
-- keep every value.
--
-- No @.hie@ file is read for a module that converts nothing.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg compiled = do
  rows <-
    select
      ( do
          r <- from (table @ConversionSite)
          where_ (r ^. ConversionSitePackage ==. val pkg)
          orderBy [asc (r ^. ConversionSiteModuleRef), asc (r ^. ConversionSiteId)]
          pure r
      )
  judged <-
    liftIO
      ( traverse
          ( \row -> do
              let site = entityVal row
              c <- compiledModuleOf (unStoredPath (conversionSiteFile site)) compiled
              pure (conversionFunctionNamed (conversionSiteFunction site) >>= findingFor site c)
          )
          rows
      )
  pure (findingsResult (catMaybes judged))

-- | One side of a conversion, as far as this rule can tell.
data Side
  = -- | A numeric type of base, whose values the rule knows.
    SideBase !NumericType
  | -- | A type the rule knows the name of and not the values.
    SideOther !String
  | -- | A type the rule cannot name, such as one the code is polymorphic in.
    SideUnknown
  deriving (Eq)

-- | The finding for one use, when the name is base's function and the types it
-- was used at are not ones the rule can show keep every value.
findingFor :: ConversionSite -> CompiledModule -> ConversionFunction -> Maybe Finding
findingFor site c function =
  let range :: SourceRange
      range = sourceRangeOfSpan (conversionSiteSpan site)
      isBase :: Bool
      isBase =
        or
          [ resolvedNameName n == conversionFunctionName function
              && resolvedNameModule n `elem` definingModules function
          | n <- compiledModuleNamesAt c range
          ]
      evidence :: [EvidenceUse]
      evidence = compiledModuleEvidenceAt c range
      -- The one type the instances of this class were handed over for.
      sideFor :: String -> Side
      sideFor cls =
        case nub [sideOf cls use | use <- evidence, typeConstructorName (evidenceUseClass use) == T.pack cls] of
          [side] -> side
          _ -> SideUnknown
      source :: Side
      source = case function of
        ConversionFunctionFromIntegral -> sideFor "Integral"
        ConversionFunctionFromInteger -> SideBase NumericTypeInteger
        ConversionFunctionRealToFrac -> sideFor "Real"
        ConversionFunctionFromRational -> SideBase NumericTypeRational
      target :: Side
      target = case function of
        ConversionFunctionFromIntegral -> sideFor "Num"
        ConversionFunctionFromInteger -> sideFor "Num"
        ConversionFunctionRealToFrac -> sideFor "Fractional"
        ConversionFunctionFromRational -> sideFor "Fractional"
      ref :: ModuleRef
      ref = conversionSiteModuleRef site
      found :: Judgement -> Finding
      found judgement =
        Finding
          { findingRule = ruleId rule,
            findingFix = nonEmptyText (T.pack (judgementFix judgement)),
            findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (conversionSiteDecl site),
            findingSpan = conversionSiteSpan site,
            findingMessage = T.pack (judgementMessage judgement)
          }
   in if isBase
        then found <$> judgementFor function source target
        else Nothing

-- | Which type an instance of a class was handed over for.
--
-- By the instance where there is one, because the instance has one name
-- where a @.hie@ file can write the type as any synonym of it.
-- The type only where no instance was chosen, which is where the caller
-- handed one over and the type is usually a type variable.
sideOf :: String -> EvidenceUse -> Side
sideOf cls use = case evidenceUseInstance use of
  Just inst -> instanceSide cls (evidenceUseBuiltFrom use) inst
  Nothing -> maybe SideUnknown typeSide (evidenceUseType use)

-- | The type an instance of base is for, by its name: @$fNumWord8@ is the
-- instance of @Num@ for @Word8@.
-- An instance for @Ratio@ is for 'Rational' when it was built out of the
-- instance for 'Integer'.
instanceSide :: String -> [ResolvedName] -> ResolvedName -> Side
instanceSide cls builtFrom inst =
  let name = T.unpack (resolvedNameName inst)
      fromBase = resolvedNameModule inst `elem` baseInstanceModules
      ofInteger = any ((== "$fIntegralInteger") . resolvedNameName) builtFrom
   in case stripPrefix (concat ["$f", cls]) name of
        Nothing -> SideOther name
        Just "Ratio"
          | fromBase && ofInteger -> SideBase NumericTypeRational
          | otherwise -> SideOther "Ratio"
        Just typeName
          | fromBase -> maybe (SideOther typeName) SideBase (numericTypeNamed typeName)
          | otherwise -> SideOther typeName

-- | The type the code was at, where no instance says which it was.
typeSide :: AppliedType -> Side
typeSide at =
  let tc = appliedTypeConstructor at
      name = T.unpack (typeConstructorName tc)
      fromBase = typeConstructorModule tc `elem` baseTypeModules
      arguments = map (fmap typeConstructorName) (appliedTypeArguments at)
   in case (name, arguments) of
        ("Ratio", [Just "Integer"]) | fromBase -> SideBase NumericTypeRational
        (_, [])
          | fromBase,
            Just numeric <- numericTypeNamed name ->
              SideBase numeric
        _ -> SideOther (unwords (name : map (maybe "_" T.unpack) arguments))

-- | What a finding says, and the one instruction for its case.
data Judgement = Judgement
  { judgementMessage :: !String,
    judgementFix :: !String
  }

-- | What to say about a conversion between these types, or Nothing when it
-- keeps every value.
judgementFor :: ConversionFunction -> Side -> Side -> Maybe Judgement
judgementFor function source target =
  let functionName :: String
      functionName = T.unpack (conversionFunctionName function)
      conversion :: String
      conversion = unwords [functionName, "from", sideName source, "to", sideName target]
      judged :: String -> [String] -> Judgement
      judged because fix =
        Judgement
          { judgementMessage = concat [conversion, because],
            judgementFix = unwords fix
          }
      unprovable :: [String] -> Judgement
      unprovable = judged ", which this rule cannot show keeps every value."
   in if keepsEveryValueByLaw function target
        then Nothing
        else case (source, target) of
          (SideBase s, SideBase t) ->
            let cannotHold :: String
                cannotHold = concat [", which cannot hold every ", numericTypeName s, "."]
             in case verdictOf s t of
                  VerdictKeepsEveryValue -> Nothing
                  VerdictDoesNotFit nearest -> Just (judged cannotHold (doesNotFitFix functionName s t nearest))
                  VerdictRounds rounded -> Just (judged cannotHold (roundsFix functionName s t rounded))
                  VerdictThroughRational floating destination ->
                    Just
                      ( judged
                          ", which goes through Rational, where a NaN arrives as -Infinity or as a large finite number, and an infinity can arrive as a finite number."
                          (throughRationalFix floating destination)
                      )
          (SideUnknown, _) -> Just (unprovable polymorphicFix)
          (_, SideUnknown) -> Just (unprovable polymorphicFix)
          (SideOther _, _) -> Just (unprovable (otherFix functionName source target))
          (SideBase _, SideOther _) -> Just (unprovable (otherFix functionName source target))

-- | How a finding names one side of a conversion.
sideName :: Side -> String
sideName = \case
  SideBase numeric -> numericTypeName numeric
  SideOther name -> name
  SideUnknown -> "a polymorphic type"

-- | What to do about a conversion to an integral type that cannot hold
-- every value of its source: a monomorphic function named after the two
-- types, which says what happens to a value that does not fit.
doesNotFitFix :: String -> NumericType -> NumericType -> NearestBound -> [String]
doesNotFitFix functionName s t nearest =
  let source = numericTypeName s
      target = numericTypeName t
      monomorphic = conversionName s t
   in [ "Replace",
        code functionName,
        "with a monomorphic function",
        concat [code (unwords [monomorphic, "::", source, "->", "Maybe", target]), ","],
        "defined once as",
        code "toIntegralSized",
        "from",
        concat [code "Data.Bits", ","],
        "and handle its",
        code "Nothing",
        "at each call;",
        case nearest of
          NearestBoundMinOrMax -> "where the nearest bound is the right answer for values out of range, define"
          NearestBoundZero -> "where 0 is the right answer for negative values, define",
        code (unwords [concat [monomorphic, "Clamped"], "::", source, "->", target]),
        "instead; otherwise keep the",
        concat [code source, "."]
      ]

-- | What to do about a conversion that loses precision: name it, once, as a
-- monomorphic function whose suppression says so, or keep the source.
roundsFix :: String -> NumericType -> NumericType -> RoundedSource -> [String]
roundsFix functionName s t rounded =
  let source = numericTypeName s
      reason = case rounded of
        RoundedSourceIntegral -> "May lose precision for large values."
        RoundedSourceRational -> "May lose precision."
   in [ "Where losing precision is wanted, define a monomorphic function",
        code (unwords [conversionName s t, "::", source, "->", numericTypeName t]),
        "once, as",
        code functionName,
        "with this finding suppressed there and",
        concat ["\"", reason, "\""],
        "as the reason, and call it here; otherwise keep the",
        concat [code source, "."]
      ]

-- | The name of a monomorphic conversion between two types: @intToWord8@.
conversionName :: NumericType -> NumericType -> String
conversionName s t = case numericTypeName s of
  first : rest -> concat [toLower first : rest, "To", numericTypeName t]
  [] -> concat ["to", numericTypeName t]

-- | What to do about realToFrac from a floating point type, which goes
-- through Rational.
throughRationalFix :: FloatingType -> Destination -> [String]
throughRationalFix floating destination = case (floating, destination) of
  (FloatingTypeFloat, DestinationFloating FloatingTypeFloat) -> ["Replace", code "realToFrac", "with", concat [code "id", "."]]
  (FloatingTypeDouble, DestinationFloating FloatingTypeDouble) -> ["Replace", code "realToFrac", "with", concat [code "id", "."]]
  (FloatingTypeFloat, DestinationFloating FloatingTypeDouble) -> ["Replace", code "realToFrac", "with", code "float2Double", "from", concat [code "GHC.Float", "."]]
  (FloatingTypeDouble, DestinationFloating FloatingTypeFloat) -> ["Replace", code "realToFrac", "with", code "double2Float", "from", concat [code "GHC.Float", ","], "which rounds and keeps NaN and the infinities."]
  (FloatingTypeFloat, DestinationRational) -> toRationalFix
  (FloatingTypeDouble, DestinationRational) -> toRationalFix
  (FloatingTypeFloat, DestinationIntegral) -> roundingFix
  (FloatingTypeDouble, DestinationIntegral) -> roundingFix

toRationalFix :: [String]
toRationalFix = ["Replace", code "realToFrac", "with", concat [code "toRational", ","], "and handle NaN and the infinities before it, which have no", concat [code "Rational", "."]]

roundingFix :: [String]
roundingFix =
  [ "Replace",
    code "realToFrac",
    "with whichever of",
    code "truncate",
    concat [code "round", ","],
    code "ceiling",
    "or",
    code "floor",
    "the code means, and handle NaN and the infinities before it."
  ]

polymorphicFix :: [String]
polymorphicFix =
  [ "Move the conversion to where both types are known, or have the caller pass in the conversion it wants."
  ]

-- | What to do about a conversion at a type outside the table.
--
-- Nothing more specific, because a type outside the table may have none of
-- the instances a ready-made conversion such as @toIntegralSized@ needs.
otherFix :: String -> Side -> Side -> [String]
otherFix functionName source target =
  [ "Replace",
    code functionName,
    "with a conversion that handles the values of",
    code (sideName source),
    "that",
    code (sideName target),
    "cannot hold, or suppress this finding and say why losing them is wanted."
  ]

-- | Code in an instruction, quoted the way the rule's fix quotes it.
code :: String -> String
code s = concat ["`", s, "`"]

-- | Whether a conversion keeps every value whatever its source is.
--
-- fromIntegral goes through toInteger, which the laws of Integral make exact,
-- and an Integer becomes an Integer or a Rational without losing anything.
keepsEveryValueByLaw :: ConversionFunction -> Side -> Bool
keepsEveryValueByLaw function target = case (function, target) of
  (ConversionFunctionFromIntegral, SideBase NumericTypeInteger) -> True
  (ConversionFunctionFromIntegral, SideBase NumericTypeRational) -> True
  _ -> False

-- | The module base defines each function in, as the compiler hopinion is
-- built with names it.
definingModules :: ConversionFunction -> [Text]
definingModules = \case
  ConversionFunctionFromIntegral -> ["GHC.Internal.Real"]
  ConversionFunctionFromInteger -> ["GHC.Internal.Num"]
  ConversionFunctionRealToFrac -> ["GHC.Internal.Real"]
  ConversionFunctionFromRational -> ["GHC.Internal.Real"]

-- | The modules that define base's instances for the types in the table.
baseInstanceModules :: [Text]
baseInstanceModules =
  [ "GHC.Internal.Real",
    "GHC.Internal.Num",
    "GHC.Internal.Float",
    "GHC.Internal.Int",
    "GHC.Internal.Word"
  ]

-- | The modules that define the types in the table.
baseTypeModules :: [Text]
baseTypeModules =
  [ "GHC.Types",
    "GHC.Internal.Int",
    "GHC.Internal.Word",
    "GHC.Internal.Real",
    "GHC.Num.Integer",
    "GHC.Num.Natural"
  ]
