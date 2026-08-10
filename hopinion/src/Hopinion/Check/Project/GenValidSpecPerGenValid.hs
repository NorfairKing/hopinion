{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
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
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | [check:ref GenValidSpecPerGenValid]
module Hopinion.Check.Project.GenValidSpecPerGenValid
  ( rule,
    ObligationMade (..),
    ObligationMet (..),
    ObligationTemplateHaskell (..),
  )
where

import Control.Monad (filterM)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist
import Database.Persist.TH
import Hopinion.Compiled (CompiledModules, compiledModuleOf)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Store

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- One table per fact rather than one per rule: an obligation made and an
-- obligation met are different things, found in different packages, and the
-- check is the join between them. Template Haskell gets its own table too,
-- because "this module holds code nothing can read" is a third fact rather than
-- a column of either, and it is read against both sides of the join.
--
-- Every key begins with the package, which is what lets two packages' stores be
-- combined by copying rows.
share
  [mkPersist sqlSettings, mkMigrate "obligationMigration"]
  [persistLowerCase|
ObligationMade
    package PackageName
    component ComponentName
    module ModuleKey
    ordinal Int
    kind ComponentKind
    file RelPath
    startLine Int
    startCol Int
    endLine Int
    endCol Int
    decl DeclName
    typeHead TypeHead
    Primary package component module ordinal
    deriving Show Eq

ObligationMet
    package PackageName
    component ComponentName
    module ModuleKey
    ordinal Int
    kind ComponentKind
    typeHead TypeHead
    Primary package component module ordinal
    deriving Show Eq

ObligationTemplateHaskell
    package PackageName
    component ComponentName
    module ModuleKey
    kind ComponentKind
    file RelPath
    use TemplateHaskellUse
    Primary package component module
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
  let record :: TemplateHaskellUse -> Carry
      record use =
        repsert
          (ObligationTemplateHaskellKey pkg component name)
          ObligationTemplateHaskell
            { obligationTemplateHaskellPackage = pkg,
              obligationTemplateHaskellComponent = component,
              obligationTemplateHaskellModule = name,
              obligationTemplateHaskellKind = kind,
              obligationTemplateHaskellFile = moduleContextPath ctx,
              obligationTemplateHaskellUse = use
            }
  case moduleContextTemplateHaskell ctx of
    NoTemplateHaskell -> pure ()
    UsesQuasiQuotes -> record UsesQuasiQuotes
    UsesSplices -> record UsesSplices
  where
    name = moduleContextModule ctx
    component = moduleContextComponentName ctx
    kind = moduleContextComponent ctx

    made (i, inst) =
      let sp = instanceFactSpan inst
       in repsert
            (ObligationMadeKey pkg component name i)
            ObligationMade
              { obligationMadePackage = pkg,
                obligationMadeComponent = component,
                obligationMadeModule = name,
                obligationMadeOrdinal = i,
                obligationMadeKind = kind,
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
        (ObligationMetKey pkg component name i)
        ObligationMet
          { obligationMetPackage = pkg,
            obligationMetComponent = component,
            obligationMetModule = name,
            obligationMetOrdinal = i,
            obligationMetKind = kind,
            obligationMetTypeHead = th
          }

    declOf sk = case sk of
      ScopeOfDecl _ d -> d
      ScopeOfFile _ -> DeclName ""

findings :: CompiledModules -> Query CheckResult
findings compiled = do
  names <- packageNames
  pairs <- packagePairs
  mconcat <$> traverse (perPackage compiled pairs) names

-- | Template Haskell threatens completeness, not truth, and the two sides of
-- the join are threatened differently.
--
-- An instance written out in a module that also splices is still an instance,
-- so the obligation it makes is reported. That module's abstention says what
-- that module might add on top, and says nothing about what is written in it.
--
-- Absence is the fragile half. The rule concludes it once, that no call is
-- anywhere in the gen package's test suite, and generated code in that test
-- suite can make the call. So an obligation left unmet in a test suite that
-- splices is downgraded to an abstention rather than reported.
perPackage :: CompiledModules -> [PackagePair] -> PackageName -> Query CheckResult
perPackage compiled pairs pkg = do
  generating <- templateHaskellModulesOf pkg ComponentLib
  made <-
    map entityVal
      <$> selectList
        [ObligationMadePackage ==. pkg, ObligationMadeKind ==. ComponentLib]
        [Asc ObligationMadeModule, Asc ObligationMadeOrdinal]
  role <- packageRoleOf pkg
  unknowable <- filterM (couldGenerateAnInstance compiled) generating
  let generatingAbstentions =
        mconcat [abstain AbstainedTemplateHaskell (wholeFileSpan (obligationTemplateHaskellFile s)) | s <- unknowable]
  rest <- case testHome pairs pkg role of
    -- The obligation would fire at every instance in a package with nowhere to
    -- put the test, so report the missing container once instead, against the
    -- cabal file where a reader would look for the gen package that is not
    -- there.
    NoGenPackage ->
      if null made
        then pure noResult
        else do
          cabal <- packageCabalOf pkg
          pure (maybe noResult (abstain AbstainedNoGenPackage . wholeFileSpan) cabal)
    GenPackage gen -> do
      tested <- testedTypes gen
      testSplicing <- splicingModulesOf gen ComponentTest
      let unmet = [m | m <- made, not (S.member (obligationMadeTypeHead m) tested)]
      pure $
        if null testSplicing
          then findingsResult (map findingFor unmet)
          else mconcat [abstain AbstainedSplicingTestSuite (spanOf m) | m <- unmet]
  pure (generatingAbstentions <> rest)

-- | Whether this module's generated code could hold an instance of the class,
-- which is the whole of what the abstention claims.
--
-- The compiler's answer discharges it when there is one. A name occurring
-- nowhere in a compiled module was generated nowhere in it, so a module that
-- never mentions the class is a module whose instances of it are all written
-- down, and reading it needs no abstention at all.
--
-- The reverse does not follow. The name set is flat, so the class may be there
-- because a constraint or a hand-written instance mentions it, and presence
-- decides nothing. That asymmetry is the reason this is worth asking: an
-- abstention is a claim of ignorance, and ignorance is discharged by a
-- negative.
-- | Asking is what reads the module's @.hie@ file, if anything ever does. Only
-- the modules that generate code are asked about, which is why a repository
-- full of them is not a repository full of reads.
couldGenerateAnInstance :: CompiledModules -> ObligationTemplateHaskell -> Query Bool
couldGenerateAnInstance compiled s = do
  found <- liftIO (compiledModuleOf (obligationTemplateHaskellModule s) compiled)
  pure $ case found of
    Nothing -> True
    Just c -> S.member obligationClass (compiledModuleNames c)

-- | Every module of one component that uses Template Haskell at all, which is
-- what threatens the set of instances the component declares: a quasiquote
-- generates instances as readily as a splice does, and @persistLowerCase@ is
-- the corpus's commonest source of instances nothing can see.
templateHaskellModulesOf :: PackageName -> ComponentKind -> Query [ObligationTemplateHaskell]
templateHaskellModulesOf pkg kind =
  map entityVal
    <$> selectList
      [ObligationTemplateHaskellPackage ==. pkg, ObligationTemplateHaskellKind ==. kind]
      [Asc ObligationTemplateHaskellModule]

-- | Only the modules that splice, which is what threatens the conclusion that a
-- call appears nowhere.
--
-- A quasiquote is not enough for that conclusion to be doubted. Its expansion is
-- a function of a body written in the file, so a test suite whose only Template
-- Haskell is @[relfile|foo.txt|]@ is one whose calls are all written down. This
-- is where the two sides differ, and it is measured rather than assumed: every
-- quasiquote in a gen package's test suite in the corpus is a path literal, and
-- treating those as blinding silenced every obligation the rule finds on two of
-- the corpus repositories, including ones confirmed by hand as genuinely
-- untested. corpus.md carries the counts.
splicingModulesOf :: PackageName -> ComponentKind -> Query [ObligationTemplateHaskell]
splicingModulesOf pkg kind =
  map entityVal
    <$> selectList
      [ ObligationTemplateHaskellPackage ==. pkg,
        ObligationTemplateHaskellKind ==. kind,
        ObligationTemplateHaskellUse ==. UsesSplices
      ]
      [Asc ObligationTemplateHaskellModule]

-- | The head type constructor with applied arguments dropped, so
-- @genValidSpec \@(Allowed (Set Int))@ satisfies the obligation arising from
-- @instance GenValid (Allowed a)@.
testedTypes :: PackageName -> Query (S.Set TypeHead)
testedTypes gen =
  S.fromList . map (obligationMetTypeHead . entityVal)
    <$> selectList [ObligationMetPackage ==. gen, ObligationMetKind ==. ComponentTest] []

-- | Where the test satisfying an obligation from this package must live. A gen
-- package tests itself; a main package is tested by its gen package, and a main
-- package with no gen package has nowhere for the test to go.
testHome :: [PackagePair] -> PackageName -> Maybe PackageRole -> GenPackage
testHome pairs pkg role = case role of
  Just RoleGen -> GenPackage pkg
  _ -> case [packagePairGen p | p <- pairs, packagePairMain p == pkg] of
    (g : _) -> g
    [] -> NoGenPackage

spanOf :: ObligationMade -> Span
spanOf m =
  Span
    { spanFile = obligationMadeFile m,
      spanStart = Position {positionLine = obligationMadeStartLine m, positionCol = obligationMadeStartCol m},
      spanEnd = Position {positionLine = obligationMadeEndLine m, positionCol = obligationMadeEndCol m}
    }

findingFor :: ObligationMade -> Finding
findingFor m =
  Finding
    { findingRule = TestGenValidSpecPerGenValid,
      findingScope =
        ScopeOfDecl
          ModuleRef
            { moduleRefComponent = obligationMadeComponent m,
              moduleRefModule = obligationMadeModule m
            }
          (obligationMadeDecl m),
      findingSpan = spanOf m,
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
