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

module Hopinion.Check.Project.SydtestOnly.Rule
  ( rule,
    ModuleImport (..),
    TestSuiteModule (..),
    TestSuiteEntryPoint (..),
  )
where

import Data.List (nub, sortOn)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import Hopinion.Compiled (CompiledModules)
import Hopinion.Facts.Component
import Hopinion.Facts.Decl (ImportSite (..))
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- Two facts, because the two findings ask different things: an import of
-- another framework is wrong wherever it is, while a test suite that never
-- reaches sydtest is wrong only as a whole.
-- Every import is kept, not only those of a test framework, because a suite
-- can reach sydtest through a library of the project, and only the library's
-- own imports say whether it does.
-- Every module of a test suite is kept, not only those that import something,
-- because a suite with no imports at all is the one the second finding is
-- about.
-- Which of a suite's modules its main-is names is a third table, because
-- @-main-is@ means the module's name does not say.
share
  [mkPersist sqlSettings, mkMigrate "sydtestOnlyMigration"]
  [persistLowerCase|
ModuleImport
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    imported ModuleKey
    deriving Show Eq

TestSuiteModule
    package PackageName
    moduleRef ModuleRef
    span Span
    deriving Show Eq

TestSuiteEntryPoint
    package PackageName
    moduleRef ModuleRef
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "TestSydtestOnly",
      ruleText = "Tests are written with sydtest.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplProject
          ProjectCheck
            { projectCheckMigration = sydtestOnlyMigration,
              projectCheckCarry = ModuleCarryFromContext carry,
              projectCheckFindings = findings
            }
    }

-- | Every module's imports, not only a test suite's, because the helpers that
-- tests share live in libraries too: a -gen library's test utilities are as
-- much a part of the tests as the specs that import them.
--
-- A module that is not Haskell source still counts as a module of its suite.
-- A discovery preprocessor's main module is one, and it is the module a
-- finding about the suite as a whole points at.
carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = do
  let ref = moduleContextRef ctx
  let kind = moduleContextComponent ctx
  mapM_
    insert_
    [ ModuleImport
        { moduleImportPackage = pkg,
          moduleImportModuleRef = ref,
          moduleImportKind = kind,
          moduleImportSpan = importSiteModuleSpan i,
          moduleImportImported = importSiteModule i
        }
    | i <- moduleContextImports ctx
    ]
  case kind of
    ComponentKindTest -> do
      insert_
        TestSuiteModule
          { testSuiteModulePackage = pkg,
            testSuiteModuleModuleRef = ref,
            testSuiteModuleSpan = wholeFileSpan (moduleContextPath ctx)
          }
      case moduleContextRole ctx of
        ModuleRoleEntryPoint _ ->
          insert_
            TestSuiteEntryPoint
              { testSuiteEntryPointPackage = pkg,
                testSuiteEntryPointModuleRef = ref
              }
        ModuleRoleOther -> pure ()
    ComponentKindLib -> pure ()
    ComponentKindApp -> pure ()
    ComponentKindBench -> pure ()

-- | Every import of another framework, and every test suite that reaches
-- sydtest neither itself nor through a library of the project.
--
-- Nothing here asks the compiler anything: which framework a module imports
-- is written in the module.
findings :: CompiledModules -> Query CheckResult
findings _ = do
  imports <- map entityVal <$> select (from (table @ModuleImport))
  suiteModules <- map entityVal <$> select (from (table @TestSuiteModule))
  entryPoints <- map entityVal <$> select (from (table @TestSuiteEntryPoint))
  let reaching = librariesReachingSydtest imports
  let sydtestUsers =
        nub
          [ suiteOf (moduleImportPackage i) (moduleImportModuleRef i)
          | i <- imports,
            moduleImportKind i == ComponentKindTest,
            reachesSydtest reaching (moduleImportImported i)
          ]
  pure
    ( findingsResult
        ( [ otherFrameworkFinding i
          | i <- sortOn moduleImportSpan imports,
            isOtherFramework (moduleImportImported i)
          ]
            ++ [ noSydtestFinding m
               | m <- suiteRepresentatives entryPoints suiteModules,
                 suiteOfModule m `notElem` sydtestUsers
               ]
        )
    )

-- | Every library module of the project that imports sydtest, itself or
-- through other library modules of the project.
--
-- By module name alone, because an import does not say which package it is
-- from.
-- Two library modules of one name in different packages are therefore taken
-- for one, which can only err towards a suite reaching sydtest, never towards
-- a finding that should not be there.
librariesReachingSydtest :: [ModuleImport] -> Set ModuleKey
librariesReachingSydtest imports =
  let libraryImports :: [(ModuleKey, ModuleKey)]
      libraryImports =
        [ (moduleRefModule (moduleImportModuleRef i), moduleImportImported i)
        | i <- imports,
          moduleImportKind i == ComponentKindLib
        ]
      grow :: Set ModuleKey -> Set ModuleKey
      grow known =
        let next = S.union known (S.fromList [m | (m, imported) <- libraryImports, reachesSydtest known imported])
         in if next == known then known else grow next
   in grow S.empty

-- | Whether importing this module brings in sydtest, given the library modules
-- known to.
reachesSydtest :: Set ModuleKey -> ModuleKey -> Bool
reachesSydtest reaching imported = moduleIsWithin sydtest imported || S.member imported reaching

-- | Which test suite a module belongs to.
--
-- The package as well as the component, because cabal holds component names
-- unique per package rather than per project.
suiteOf :: PackageName -> ModuleRef -> (PackageName, ComponentName)
suiteOf pkg ref = (pkg, moduleRefComponent ref)

suiteOfModule :: TestSuiteModule -> (PackageName, ComponentName)
suiteOfModule m = suiteOf (testSuiteModulePackage m) (testSuiteModuleModuleRef m)

-- | One module per test suite, for a finding about the suite to point at: its
-- main module if it has one, since that is where a reader looks first, and
-- otherwise its first module.
suiteRepresentatives :: [TestSuiteEntryPoint] -> [TestSuiteModule] -> [TestSuiteModule]
suiteRepresentatives entryPoints ms =
  let isEntryPoint :: TestSuiteModule -> Bool
      isEntryPoint m =
        (testSuiteModulePackage m, testSuiteModuleModuleRef m)
          `elem` [(testSuiteEntryPointPackage e, testSuiteEntryPointModuleRef e) | e <- entryPoints]
   in [ m
      | suite <- nub (map suiteOfModule ms),
        let inSuite = [m' | m' <- sortOn testSuiteModuleSpan ms, suiteOfModule m' == suite],
        m <- take 1 (filter isEntryPoint inSuite ++ inSuite)
      ]

otherFrameworkFinding :: ModuleImport -> Finding
otherFrameworkFinding i =
  Finding
    { findingRule = ruleId rule,
      findingFix = fixLines (importFix (moduleImportImported i)),
      findingScope = ScopeKeyOfImport (moduleImportModuleRef i) (moduleImportImported i),
      findingSpan = moduleImportSpan i,
      findingMessage =
        T.concat
          [ "An import of another test framework: ",
            unModuleKey (moduleImportImported i),
            "."
          ]
    }

noSydtestFinding :: TestSuiteModule -> Finding
noSydtestFinding m =
  let ref = testSuiteModuleModuleRef m
   in Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (suiteFix (moduleRefComponent ref)),
          findingScope = ScopeKeyOfFile ref,
          findingSpan = testSuiteModuleSpan m,
          findingMessage =
            T.concat
              [ "A test suite that never reaches Test.Syd: ",
                unComponentName (moduleRefComponent ref),
                "."
              ]
        }

sydtest :: Text
sydtest = "Test.Syd"

-- | Whether a module belongs to a test framework that runs tests itself.
--
-- QuickCheck is not one: sydtest runs its properties, and genvalidity is built
-- on it.
-- tasty-bench is not one either, though it lives under tasty's name: it runs
-- benchmarks, which are not tests.
isOtherFramework :: ModuleKey -> Bool
isOtherFramework imported =
  any (`moduleIsWithin` imported) otherFrameworks
    && not (moduleIsWithin "Test.Tasty.Bench" imported)

otherFrameworks :: [Text]
otherFrameworks =
  [ -- hspec, and the libraries around it, such as hspec-expectations
    "Test.Hspec",
    -- tasty, and every tasty-* provider
    "Test.Tasty",
    "Test.HUnit",
    -- test-framework, and every test-framework-* provider
    "Test.Framework",
    -- Cabal's detailed-0.9 test interface
    "Distribution.TestSuite"
  ]

-- | What replaces an import of another framework, with the translation of
-- that framework's functions where one is known.
importFix :: ModuleKey -> [String]
importFix imported =
  let name = T.unpack (unModuleKey imported)
      translation :: [String]
      translation
        | moduleIsWithin "Test.Hspec" imported =
            ["Replace hspec's `describe`, `it`, `shouldBe` and `prop` with sydtest's functions of the same names."]
        | moduleIsWithin "Test.Tasty" imported || moduleIsWithin "Test.Framework" imported =
            ["Replace `testGroup` with `describe`, and `testCase` or `testProperty` with `it`."]
        | moduleIsWithin "Distribution.TestSuite" imported =
            ["Change the test suite's `type` from `detailed-0.9` to `exitcode-stdio-1.0`, with a `main-is`."]
        | otherwise = []
   in [ unwords
          [ "Replace this import of",
            concat ["`", name, "`"],
            "with `import Test.Syd`, and add sydtest to the component's dependencies, in package.yaml if the package uses hpack."
          ]
      ]
        ++ translation
        ++ [ unwords
               [ "Remove the package that provides",
                 concat ["`", name, "`"],
                 "from the dependencies once nothing else imports it."
               ]
           ]

suiteFix :: ComponentName -> [String]
suiteFix component =
  let name = concat ["`", T.unpack (unComponentName component), "`"]
   in [ unwords
          [ "Write every test of",
            name,
            "with sydtest: `import Test.Syd`, and add sydtest to the dependencies of",
            concat [name, ","],
            "in package.yaml if the package uses hpack."
          ],
        unwords
          [ "Make the main module of",
            name,
            "hold only `{-# OPTIONS_GHC -F -pgmF sydtest-discover #-}`, instead of hspec-discover or a hand-written list of test modules."
          ]
      ]
