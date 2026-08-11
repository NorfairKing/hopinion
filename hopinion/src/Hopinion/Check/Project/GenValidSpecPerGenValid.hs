{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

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
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import Hopinion.Compiled (CompiledModules, couldGenerateMentionOf)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Store

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- One table per fact rather than one per rule: an obligation made and an
-- obligation met are different things, found in different packages, and the
-- check is the join between them, which is a left join and a null check rather
-- than two lists folded together in Haskell. Template Haskell gets its own
-- table too, because "this module holds code nothing can read" is a third fact
-- rather than a column of either, and it is read against both sides of the join.
--
-- No keys. A fact is a row, two instances in one module are two rows, and there
-- is nothing to overwrite. A module's identity is one column rather than two,
-- so a join has nothing to compare but the whole of it.
share
  [mkPersist sqlSettings, mkMigrate "obligationMigration"]
  [persistLowerCase|
ObligationMade
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    decl DeclName
    typeHead TypeHead
    deriving Show Eq

ObligationMet
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    typeHead TypeHead
    deriving Show Eq

ObligationTemplateHaskell
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    file RelPath
    use TemplateHaskellUse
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
  mapM_ made [i | i <- moduleContextInstances ctx, instanceFactClass i == obligationClass]
  mapM_
    met
    [ typeAppFactHead ta
    | ta <- moduleContextTypeApps ctx,
      typeAppFactFunction ta == obligationCombinator
    ]
  let record :: TemplateHaskellUse -> Carry
      record use =
        insert_
          ObligationTemplateHaskell
            { obligationTemplateHaskellPackage = pkg,
              obligationTemplateHaskellModuleRef = ref,
              obligationTemplateHaskellKind = kind,
              obligationTemplateHaskellFile = moduleContextPath ctx,
              obligationTemplateHaskellUse = use
            }
  case moduleContextTemplateHaskell ctx of
    NoTemplateHaskell -> pure ()
    UsesQuasiQuotes -> record UsesQuasiQuotes
    UsesSplices -> record UsesSplices
  where
    ref = moduleContextRef ctx
    kind = moduleContextComponent ctx

    made inst =
      insert_
        ObligationMade
          { obligationMadePackage = pkg,
            obligationMadeModuleRef = ref,
            obligationMadeKind = kind,
            obligationMadeSpan = instanceFactSpan inst,
            obligationMadeDecl = declOf (instanceFactScope inst),
            obligationMadeTypeHead = instanceFactType inst
          }

    met th =
      insert_
        ObligationMet
          { obligationMetPackage = pkg,
            obligationMetModuleRef = ref,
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
  role <- packageRoleOf pkg
  unknowable <- filterM (couldGenerateAnInstance compiled) generating
  let generatingAbstentions =
        mconcat [abstain AbstainedTemplateHaskell (wholeFileSpan (obligationTemplateHaskellFile s)) | s <- unknowable]
  rest <- case testHome pairs pkg role of
    -- The obligation would fire at every instance in a package with nowhere to
    -- put the test, so report the missing container once instead, against the
    -- cabal file where a reader would look for the gen package that is not
    -- there.
    NoGenPackage -> do
      anyMade <- packageMakesAnObligation pkg
      if not anyMade
        then pure noResult
        else do
          cabal <- packageCabalOf pkg
          pure (maybe noResult (abstain AbstainedNoGenPackage . wholeFileSpan) cabal)
    GenPackage gen -> do
      unmet <- obligationsUnmetIn pkg gen
      testSplicing <- splicingModulesOf gen ComponentTest
      pure $
        if null testSplicing
          then findingsResult (map findingFor unmet)
          else mconcat [abstain AbstainedSplicingTestSuite (obligationMadeSpan m) | m <- unmet]
  pure (generatingAbstentions <> rest)

-- | Whether this package's library makes any obligation at all.
--
-- Asked only where there is nowhere for a test to live, which is the case that
-- reports the missing container once instead of every obligation under it. So
-- the question is whether there are any, and an existence check says that,
-- rather than fetching every row to look at the length of the list.
packageMakesAnObligation :: PackageName -> Query Bool
packageMakesAnObligation pkg =
  not . null
    <$> select
      ( do
          made <- from (table @ObligationMade)
          where_ (made ^. ObligationMadePackage ==. val pkg)
          where_ (made ^. ObligationMadeKind ==. val ComponentLib)
          limit 1
          pure (made ^. ObligationMadeId)
      )

-- | The rule itself: an instance in this package's library with no call to the
-- combinator anywhere in the gen package's test suite.
--
-- A left join and a null check, which is what "this is required and it is
-- missing" is. It is written as a query rather than as a fold over two lists
-- because that is what it is, and because the five obligation rules still to
-- come are this same query with another class and another combinator in it.
--
-- The join is on the type head alone. That is deliberately lossy and is the
-- whole of obligations.md's answer to @genValidSpec \@(Allowed (Set Int))@: it
-- answers "is this type tested at all" rather than "is this instantiation
-- tested", and the stricter question produces findings nobody wants.
obligationsUnmetIn :: PackageName -> PackageName -> Query [ObligationMade]
obligationsUnmetIn pkg gen =
  map entityVal
    <$> select
      ( do
          (made :& met) <-
            from
              ( table @ObligationMade
                  `leftJoin` table @ObligationMet
                    `on` ( \(made :& met) ->
                             met ?. ObligationMetTypeHead ==. just (made ^. ObligationMadeTypeHead)
                               &&. met ?. ObligationMetPackage ==. just (val gen)
                               &&. met ?. ObligationMetKind ==. just (val ComponentTest)
                         )
              )
          where_ (made ^. ObligationMadePackage ==. val pkg)
          where_ (made ^. ObligationMadeKind ==. val ComponentLib)
          where_ (isNothing (met ?. ObligationMetTypeHead))
          orderBy [asc (made ^. ObligationMadeModuleRef), asc (made ^. ObligationMadeId)]
          pure made
      )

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
couldGenerateAnInstance compiled s =
  liftIO (couldGenerateMentionOf obligationClass (moduleRefModule (obligationTemplateHaskellModuleRef s)) compiled)

-- | Every module of one component that uses Template Haskell at all, which is
-- what threatens the set of instances the component declares: a quasiquote
-- generates instances as readily as a splice does, and @persistLowerCase@ is
-- the corpus's commonest source of instances nothing can see.
templateHaskellModulesOf :: PackageName -> ComponentKind -> Query [ObligationTemplateHaskell]
templateHaskellModulesOf pkg kind =
  map entityVal
    <$> select
      ( do
          generating <- from (table @ObligationTemplateHaskell)
          where_ (generating ^. ObligationTemplateHaskellPackage ==. val pkg)
          where_ (generating ^. ObligationTemplateHaskellKind ==. val kind)
          orderBy [asc (generating ^. ObligationTemplateHaskellModuleRef)]
          pure generating
      )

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
    <$> select
      ( do
          splicing <- from (table @ObligationTemplateHaskell)
          where_ (splicing ^. ObligationTemplateHaskellPackage ==. val pkg)
          where_ (splicing ^. ObligationTemplateHaskellKind ==. val kind)
          where_ (splicing ^. ObligationTemplateHaskellUse ==. val UsesSplices)
          orderBy [asc (splicing ^. ObligationTemplateHaskellModuleRef)]
          pure splicing
      )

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
      findingScope =
        ScopeOfDecl
          (obligationMadeModuleRef m)
          (obligationMadeDecl m),
      findingSpan = obligationMadeSpan m,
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
