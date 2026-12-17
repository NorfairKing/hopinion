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

module Hopinion.Check.Package.NoPartialListFunctions.Rule (rule) where

import Control.Monad.IO.Class (liftIO)
import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import GHC.Hs (GhcPs, HsExpr)
import Hopinion.Check.Package.NoPartialListFunctions.Extract
import Hopinion.Check.Package.NoPartialListFunctions.Fact
import Hopinion.Compiled (CompiledModules, compiledModuleOf, sourceRangeOfSpan)
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Hie (ResolvedName (..), compiledModuleNamesAt)
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

-- | This rule's table, defined here because this rule is the only thing that
-- writes it and the only thing that reads it.
--
-- Carried rather than found in the module phase, because which function a
-- name is takes the module's @.hie@ file, which the module phase does not have.
share
  [mkPersist sqlSettings, mkMigrate "partialListCandidateMigration"]
  [persistLowerCase|
PartialListCandidate
    package PackageName
    moduleRef ModuleRef
    file StoredPath
    name Text
    span Span
    decl DeclName Maybe
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoPartialListFunctions",
      ruleText = "Do not use head, tail, init, last, !! or genericIndex; handle the missing case.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = partialListCandidateMigration,
              packageCheckCarry = ModuleCarryOverNodes carry,
              packageCheckFindings = findings
            }
    }

-- | Functions that fail on an input their type permits, by the module that
-- defines them and what they fail on.
--
-- The module that defines a function rather than one that exports it, since
-- that is what the compiler records.
-- As the compiler hopinion is built with defines them, because that is the
-- only compiler whose files it can read.
--
-- 'Data.List.NonEmpty.head' and its siblings are not here: they are total, and
-- they are what the fix asks for.
-- Indexing a NonEmpty is as partial as indexing a list, so its @!!@ is.
data PartialFunctions = PartialFunctions
  { partialFunctionsModule :: !Text,
    partialFunctionsNames :: ![Text],
    -- | What they fail on, for the finding's message.
    partialFunctionsOn :: !Text
  }

partialFunctions :: [PartialFunctions]
partialFunctions =
  let textFunctions :: [Text]
      textFunctions = ["head", "tail", "init", "last"]
   in [ PartialFunctions
          { partialFunctionsModule = "GHC.Internal.List",
            partialFunctionsNames = ["head", "tail", "init", "last", "!!"],
            partialFunctionsOn = "a list"
          },
        PartialFunctions
          { partialFunctionsModule = "GHC.Internal.Data.OldList",
            partialFunctionsNames = ["genericIndex"],
            partialFunctionsOn = "a list"
          },
        PartialFunctions
          { partialFunctionsModule = "Data.Text",
            partialFunctionsNames = textFunctions,
            partialFunctionsOn = "a Text"
          },
        PartialFunctions
          { partialFunctionsModule = "Data.Text.Lazy",
            partialFunctionsNames = textFunctions,
            partialFunctionsOn = "a lazy Text"
          },
        PartialFunctions
          { partialFunctionsModule = "Data.List.NonEmpty",
            partialFunctionsNames = ["!!"],
            partialFunctionsOn = "a NonEmpty"
          }
      ]

-- | What a resolved name fails on, when it is one of the partial functions.
partialOn :: ResolvedName -> Maybe Text
partialOn rn =
  listToMaybe
    [ partialFunctionsOn p
    | p <- partialFunctions,
      partialFunctionsModule p == resolvedNameModule rn,
      resolvedNameName rn `elem` partialFunctionsNames p
    ]

-- | Every use spelled like a partial function, whichever function it is.
carry :: PackageName -> ModuleContext -> ParsedModule -> [HsExpr GhcPs] -> Carry
carry pkg ctx _ exprs =
  mapM_
    insert_
    [ PartialListCandidate
        { partialListCandidatePackage = pkg,
          partialListCandidateModuleRef = moduleContextRef ctx,
          partialListCandidateFile = StoredPath (moduleContextPath ctx),
          partialListCandidateName = candidateName c,
          partialListCandidateSpan = candidateSpan c,
          partialListCandidateDecl = candidateDecl c
        }
    | c <- candidatesOf (S.fromList (concatMap partialFunctionsNames partialFunctions)) ctx exprs
    ]

-- | Every use the compiler says is one of the partial functions.
--
-- Only a use spelled like one is looked up, so a module with none is never
-- asked about.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg compiled = do
  candidates <-
    select
      ( do
          c <- from (table @PartialListCandidate)
          where_ (c ^. PartialListCandidatePackage ==. val pkg)
          orderBy [asc (c ^. PartialListCandidateModuleRef), asc (c ^. PartialListCandidateId)]
          pure c
      )
  resolved <-
    liftIO
      ( traverse
          ( \(Entity _ c) -> do
              m <- compiledModuleOf (unStoredPath (partialListCandidateFile c)) compiled
              pure (c, compiledModuleNamesAt m (sourceRangeOfSpan (partialListCandidateSpan c)))
          )
          candidates
      )
  pure
    ( findingsResult
        [ findingFor c failsOn
        | (c, names) <- resolved,
          Just failsOn <- [listToMaybe (mapMaybe partialOn names)]
        ]
    )

findingFor :: PartialListCandidate -> Text -> Finding
findingFor c failsOn =
  let ref = partialListCandidateModuleRef c
   in Finding
        { findingRule = ruleId rule,
          findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (partialListCandidateDecl c),
          findingSpan = partialListCandidateSpan c,
          findingMessage = T.pack (unwords ["The partial", T.unpack (partialListCandidateName c), "on", concat [T.unpack failsOn, "."]]),
          findingFix = Nothing
        }
