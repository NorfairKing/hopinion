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
      found :: String -> Finding
      found message =
        Finding
          { findingRule = ruleId rule,
            findingFix = Nothing,
            findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (conversionSiteDecl site),
            findingSpan = conversionSiteSpan site,
            findingMessage = T.pack message
          }
   in if isBase
        then found <$> messageFor function source target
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

-- | What to say about a conversion between these types, or Nothing when it
-- keeps every value.
messageFor :: ConversionFunction -> Side -> Side -> Maybe String
messageFor function source target =
  let nameOf :: Side -> String
      nameOf = \case
        SideBase numeric -> numericTypeName numeric
        SideOther name -> name
        SideUnknown -> "a polymorphic type"
      conversion :: String
      conversion =
        unwords
          [ T.unpack (conversionFunctionName function),
            "from",
            nameOf source,
            "to",
            nameOf target
          ]
      unprovable :: String
      unprovable = concat [conversion, ", which this rule cannot show keeps every value."]
   in if keepsEveryValueByLaw function target
        then Nothing
        else case (source, target) of
          (SideBase s, SideBase t) -> case verdictOf s t of
            VerdictKeepsEveryValue -> Nothing
            VerdictNarrows -> Just (concat [conversion, ", which cannot hold every ", numericTypeName s, "."])
            VerdictThroughRational ->
              Just
                ( concat
                    [ conversion,
                      ", which goes through Rational, where a NaN arrives as -Infinity or as a large finite number, and an infinity can arrive as a finite number."
                    ]
                )
          (SideBase _, SideOther _) -> Just unprovable
          (SideBase _, SideUnknown) -> Just unprovable
          (SideOther _, _) -> Just unprovable
          (SideUnknown, _) -> Just unprovable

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
