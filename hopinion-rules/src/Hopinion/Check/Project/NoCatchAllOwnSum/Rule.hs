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

module Hopinion.Check.Project.NoCatchAllOwnSum.Rule (rule) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import GHC.Hs (GhcPs, LHsExpr, MatchGroup)
import Hopinion.Check.Project.NoCatchAllOwnSum.Extract
import Hopinion.Check.Project.NoCatchAllOwnSum.Fact
import Hopinion.Compiled (CompiledModules, compiledModuleOf)
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Hie (SourceRange (..), TypeConstructor (..), compiledModuleTypeAt)
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- Two, because a catch-all and the type it matches on are usually in different
-- modules, and often in different packages.
-- Which type a catch-all matches on is answered from its module's @.hie@
-- file, which the module phase does not have.
share
  [mkPersist sqlSettings, mkMigrate "noCatchAllOwnSumMigration"]
  [persistLowerCase|
CatchAllSite
    moduleRef ModuleRef
    file StoredPath
    span Span
    decl DeclName Maybe
    deriving Show Eq

OwnSumType
    defining ModuleKey
    name Text
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsNoCatchAllOwnSum",
      ruleText = "Match on the project's own sum types by constructor, not with a catch-all.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = noCatchAllOwnSumMigration,
              projectCheckCarry = ModuleCarryOverNodes carry,
              projectCheckFindings = findings
            }
    }

-- | Every catch-all, whatever it matches on, and every sum type, wherever it
-- is used: which of the one is on which of the other takes the compiler.
carry :: PackageName -> ModuleContext -> ParsedModule -> [MatchGroup GhcPs (LHsExpr GhcPs)] -> Carry
carry _ ctx parsed groups = do
  mapM_
    insert_
    [ CatchAllSite
        { catchAllSiteModuleRef = moduleContextRef ctx,
          catchAllSiteFile = StoredPath (moduleContextPath ctx),
          catchAllSiteSpan = catchAllSpan c,
          catchAllSiteDecl = catchAllDecl c
        }
    | c <- catchAllsOf ctx groups
    ]
  mapM_
    insert_
    [ OwnSumType
        { ownSumTypeDefining = moduleContextModule ctx,
          ownSumTypeName = unSumType t
        }
    | t <- sumTypesOf parsed
    ]

-- | Every catch-all the compiler says matches on a sum type of the project.
--
-- By the name of the type and the module that defines it, because that is all
-- a @.hie@ file says about a type, and a module name is what the two sides
-- share.
findings :: CompiledModules -> Query CheckResult
findings compiled = do
  sites <- map entityVal <$> select (from (table @CatchAllSite))
  types <- map entityVal <$> select (from (table @OwnSumType))
  let owned = S.fromList [(ownSumTypeDefining t, ownSumTypeName t) | t <- types]
  typed <- liftIO (traverse (\s -> (,) s <$> typeOf s) sites)
  pure
    ( findingsResult
        [ findingFor s (typeConstructorName tc)
        | (s, Just tc) <- typed,
          S.member (ModuleKey (typeConstructorModule tc), typeConstructorName tc) owned
        ]
    )
  where
    typeOf :: CatchAllSite -> IO (Maybe TypeConstructor)
    typeOf s = do
      c <- compiledModuleOf (unStoredPath (catchAllSiteFile s)) compiled
      pure (compiledModuleTypeAt c (rangeOf (catchAllSiteSpan s)))

rangeOf :: Span -> SourceRange
rangeOf sp =
  SourceRange
    { sourceRangeStartLine = fromIntegral (positionLine (spanStart sp)),
      sourceRangeStartColumn = fromIntegral (positionCol (spanStart sp)),
      sourceRangeEndLine = fromIntegral (positionLine (spanEnd sp)),
      sourceRangeEndColumn = fromIntegral (positionCol (spanEnd sp))
    }

findingFor :: CatchAllSite -> Text -> Finding
findingFor s typeName =
  let ref = catchAllSiteModuleRef s
   in Finding
        { findingRule = ruleId rule,
          findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (catchAllSiteDecl s),
          findingSpan = catchAllSiteSpan s,
          findingMessage = T.concat ["A catch-all over ", typeName, ", which this project defines."]
        }
