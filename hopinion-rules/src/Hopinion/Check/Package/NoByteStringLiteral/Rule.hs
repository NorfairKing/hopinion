{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Hopinion.Check.Package.NoByteStringLiteral.Rule (rule) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import Hopinion.Check.Package.NoByteStringLiteral.Extract
import Hopinion.Check.Package.NoByteStringLiteral.Fact
import Hopinion.Compiled (CompiledModules, compiledModuleOf, sourceRangeOfSpan)
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Hie (EvidenceUse (..), ResolvedName (..), TypeConstructor (..), compiledModuleEvidenceAt)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

-- | This rule's table, defined here because this rule is the only thing that
-- writes it and the only thing that reads it.
--
-- One row per piece of code that could call @fromString@.
-- Which ones do, and at which type, is answered from the module's @.hie@
-- file, which the module phase does not have.
share
  [mkPersist sqlSettings, mkMigrate "byteStringLiteralMigration"]
  [persistLowerCase|
FromStringCandidate
    package PackageName
    moduleRef ModuleRef
    file StoredPath
    span Span
    decl DeclName Maybe
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoByteStringLiteral",
      ruleText = "Encode Text as UTF-8 rather than use fromString at a ByteString type.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = byteStringLiteralMigration,
              packageCheckCarry = ModuleCarryFromContext carry,
              packageCheckFindings = findings
            }
    }

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = case moduleContextSyntax ctx of
  ModuleSyntaxParsed parsed _ ->
    mapM_
      insert_
      [ FromStringCandidate
          { fromStringCandidatePackage = pkg,
            fromStringCandidateModuleRef = moduleContextRef ctx,
            fromStringCandidateFile = StoredPath (moduleContextPath ctx),
            fromStringCandidateSpan = fromStringSiteSpan site,
            fromStringCandidateDecl = fromStringSiteDecl site
          }
      | site <- fromStringSitesOf ctx parsed
      ]
  ModuleSyntaxFailed _ _ -> pure ()
  ModuleSyntaxNotHaskellSource -> pure ()

-- | Every candidate the compiler handed an @IsString@ instance that truncates.
--
-- By the instance rather than by the type of the code, because a type can be
-- written as a synonym, and the instance is what decides what @fromString@
-- does.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg compiled = do
  candidates <-
    select
      ( do
          c <- from (table @FromStringCandidate)
          where_ (c ^. FromStringCandidatePackage ==. val pkg)
          orderBy [asc (c ^. FromStringCandidateModuleRef), asc (c ^. FromStringCandidateId)]
          pure c
      )
  truncating <-
    liftIO
      ( traverse
          ( \(Entity _ c) -> do
              m <- compiledModuleOf (unStoredPath (fromStringCandidateFile c)) compiled
              let evidence = compiledModuleEvidenceAt m (sourceRangeOfSpan (fromStringCandidateSpan c))
              pure
                ( c,
                  listToMaybe
                    [ name
                    | use <- evidence,
                      isIsString (evidenceUseClass use),
                      inst <- maybe id (:) (evidenceUseInstance use) (evidenceUseBuiltFrom use),
                      Just name <- [byteStringInstanceName inst]
                    ]
                )
          )
          candidates
      )
  pure (findingsResult [findingFor c name | (c, Just name) <- truncating])

-- | Whether a class is base's @IsString@, which recent versions of base
-- re-export from @ghc-internal@.
isIsString :: TypeConstructor -> Bool
isIsString tc =
  typeConstructorName tc == "IsString"
    && typeConstructorModule tc `elem` ["Data.String", "GHC.Internal.Data.String"]

-- | How a finding names a byte string type, when this is its @IsString@
-- instance.
--
-- By the instance rather than by the type, because a @.hie@ file can write a
-- type as any synonym of it, and an instance has one name.
-- Whether the code was handed this instance or one built from it, such as
-- that of @CI ByteString@, its @fromString@ is the one that truncates.
--
-- An instance is told apart by the module that defines it, which is an
-- internal module of bytestring.
byteStringInstanceName :: ResolvedName -> Maybe String
byteStringInstanceName inst = case (resolvedNameModule inst, resolvedNameName inst) of
  ("Data.ByteString.Internal.Type", "$fIsStringByteString") -> Just "a strict ByteString"
  ("Data.ByteString.Lazy.Internal", "$fIsStringByteString") -> Just "a lazy ByteString"
  ("Data.ByteString.Short.Internal", "$fIsStringShortByteString") -> Just "a ShortByteString"
  _ -> Nothing

findingFor :: FromStringCandidate -> String -> Finding
findingFor c typeName =
  let ref = fromStringCandidateModuleRef c
   in Finding
        { findingRule = ruleId rule,
          findingFix = Nothing,
          findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (fromStringCandidateDecl c),
          findingSpan = fromStringCandidateSpan c,
          findingMessage =
            T.pack
              ( unwords
                  [ "This fromString is that of",
                    concat [typeName, ","],
                    "which keeps only the low 8 bits of each character."
                  ]
              )
        }
