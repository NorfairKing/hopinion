{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | [check:ref GenValidSpecPerGenValid]
module Hopinion.Check.Project.GenValidSpecPerGenValid
  ( rule,
    ObligationMade (..),
    ObligationMet (..),
    ObligationSplicer (..),
  )
where

import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist
import Database.Persist.TH
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Store

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- One table per fact rather than one per rule: an obligation made and an
-- obligation met are different things, found in different packages, and the
-- check is the join between them. Splicing gets its own table too, because
-- "this module cannot be read for instances" is a third fact rather than a
-- column of either.
--
-- Every key begins with the package, which is what lets two packages' stores be
-- combined by copying rows.
share
  [mkPersist sqlSettings, mkMigrate "obligationMigration"]
  [persistLowerCase|
ObligationMade
    package PackageName
    module ModuleKey
    ordinal Int
    component ComponentKind
    file RelPath
    startLine Int
    startCol Int
    endLine Int
    endCol Int
    decl DeclName
    typeHead TypeHead
    Primary package module ordinal
    deriving Show Eq

ObligationMet
    package PackageName
    module ModuleKey
    ordinal Int
    component ComponentKind
    typeHead TypeHead
    Primary package module ordinal
    deriving Show Eq

ObligationSplicer
    package PackageName
    module ModuleKey
    component ComponentKind
    file RelPath
    Primary package module
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = TestGenValidSpecPerGenValid,
      ruleClass = ClassRatchet,
      ruleGuide = GuideRef "testing.md" "For every GenValid instance, have a genValidSpec @FooBar",
      ruleText =
        "A GenValid instance creates an obligation: genValidSpec @T must be called\
        \ in the test suite of that package's gen package.",
      ruleImpl =
        ProjectRule
          ProjectCheck
            { projectCheckMigration = obligationMigration,
              projectCheckCarry = carry,
              projectCheckFindings = findings
            }
    }

obligationClass :: Text
obligationClass = "GenValid"

obligationCombinator :: Text
obligationCombinator = "genValidSpec"

carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  mapM_ made (zip [0 ..] [i | i <- moduleContextInstances ctx, instanceFactClass i == obligationClass])
  mapM_
    met
    ( zip
        [0 ..]
        [ typeAppFactHead ta
        | ta <- moduleContextTypeApps ctx,
          typeAppFactFunction ta == obligationCombinator
        ]
    )
  case moduleContextTemplateHaskell ctx of
    NoTemplateHaskell -> pure ()
    UsesTemplateHaskell ->
      repsert
        (ObligationSplicerKey pkg name)
        ObligationSplicer
          { obligationSplicerPackage = pkg,
            obligationSplicerModule = name,
            obligationSplicerComponent = component,
            obligationSplicerFile = moduleContextPath ctx
          }
  where
    name = moduleContextModule ctx
    component = moduleContextComponent ctx

    made (i, inst) =
      let sp = instanceFactSpan inst
       in repsert
            (ObligationMadeKey pkg name i)
            ObligationMade
              { obligationMadePackage = pkg,
                obligationMadeModule = name,
                obligationMadeOrdinal = i,
                obligationMadeComponent = component,
                obligationMadeFile = spanFile sp,
                obligationMadeStartLine = positionLine (spanStart sp),
                obligationMadeStartCol = positionCol (spanStart sp),
                obligationMadeEndLine = positionLine (spanEnd sp),
                obligationMadeEndCol = positionCol (spanEnd sp),
                obligationMadeDecl = declOf (instanceFactScope inst),
                obligationMadeTypeHead = instanceFactType inst
              }

    met (i, th) =
      repsert
        (ObligationMetKey pkg name i)
        ObligationMet
          { obligationMetPackage = pkg,
            obligationMetModule = name,
            obligationMetOrdinal = i,
            obligationMetComponent = component,
            obligationMetTypeHead = th
          }

    declOf sk = case sk of
      ScopeOfDecl _ d -> d
      ScopeOfFile _ -> DeclName ""

findings :: Query CheckResult
findings = do
  names <- packageNames
  pairs <- packagePairs
  mconcat <$> traverse (perPackage pairs) names

perPackage :: [PackagePair] -> PackageName -> Query CheckResult
perPackage pairs pkg = do
  splicing <-
    map entityVal
      <$> selectList
        [ObligationSplicerPackage ==. pkg, ObligationSplicerComponent ==. ComponentLib]
        [Asc ObligationSplicerModule]
  let spliced = S.fromList (map obligationSplicerModule splicing)
  readable <-
    filter (\m -> not (S.member (obligationMadeModule m) spliced))
      . map entityVal
      <$> selectList
        [ObligationMadePackage ==. pkg, ObligationMadeComponent ==. ComponentLib]
        [Asc ObligationMadeModule, Asc ObligationMadeOrdinal]
  role <- packageRoleOf pkg
  let splicingAbstentions =
        mconcat [abstain AbstainedTemplateHaskell (wholeFileSpan (obligationSplicerFile s)) | s <- splicing]
  rest <- case testHome pairs pkg role of
    -- The obligation would fire at every instance in a package with nowhere to
    -- put the test, so report the missing container once instead, against the
    -- cabal file where a reader would look for the gen package that is not
    -- there.
    NoGenPackage ->
      if null readable
        then pure noResult
        else do
          cabal <- packageCabalOf pkg
          pure (maybe noResult (abstain AbstainedNoGenPackage . wholeFileSpan) cabal)
    GenPackage gen -> do
      tested <- testedTypes gen
      pure (findingsResult [findingFor m | m <- readable, not (S.member (obligationMadeTypeHead m) tested)])
  pure (splicingAbstentions <> rest)

-- | The head type constructor with applied arguments dropped, so
-- @genValidSpec \@(Allowed (Set Int))@ satisfies the obligation arising from
-- @instance GenValid (Allowed a)@.
testedTypes :: PackageName -> Query (S.Set TypeHead)
testedTypes gen =
  S.fromList . map (obligationMetTypeHead . entityVal)
    <$> selectList [ObligationMetPackage ==. gen, ObligationMetComponent ==. ComponentTest] []

-- | Where the test satisfying an obligation from this package must live. A gen
-- package tests itself; a main package is tested by its gen package, and a main
-- package with no gen package has nowhere for the test to go.
testHome :: [PackagePair] -> PackageName -> Maybe PackageRole -> GenPackage
testHome pairs pkg role = case role of
  Just RoleGen -> GenPackage pkg
  _ -> case [packagePairGen p | p <- pairs, packagePairMain p == pkg] of
    (g : _) -> g
    [] -> NoGenPackage

findingFor :: ObligationMade -> Finding
findingFor m =
  Finding
    { findingRule = TestGenValidSpecPerGenValid,
      findingScope = ScopeOfDecl (obligationMadeModule m) (obligationMadeDecl m),
      findingSpan =
        Span
          { spanFile = obligationMadeFile m,
            spanStart = Position {positionLine = obligationMadeStartLine m, positionCol = obligationMadeStartCol m},
            spanEnd = Position {positionLine = obligationMadeEndLine m, positionCol = obligationMadeEndCol m}
          },
      findingMessage =
        T.pack
          ( unwords
              [ "No",
                T.unpack obligationCombinator,
                "@" ++ T.unpack (typeHeadText (obligationMadeTypeHead m)),
                "anywhere in the matching gen package's test suite."
              ]
          )
    }

abstain :: AbstentionReason -> Span -> CheckResult
abstain reason sp =
  CheckResult
    { checkResultFindings = [],
      checkResultAbstentions =
        [ Abstention
            { abstentionRule = TestGenValidSpecPerGenValid,
              abstentionSpan = sp,
              abstentionReason = reason
            }
        ]
    }
