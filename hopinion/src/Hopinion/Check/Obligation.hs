{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the rules that say required code must exist have in common, short of
-- their facts: a set of instances in a package's library obliges a call in the
-- test suite of that package's gen package, or in its own test suite when it
-- has no gen package.
--
-- [check:tag ObligationPipeline] Each obligation rule keeps its facts in tables
-- of its own and writes out the whole pipeline over them itself: what it
-- records of a module, the obligations a splice generated, and the join that
-- finds the unmet ones.
-- Those pipelines are copies of one another, so a change to one is a change to
-- consider in all of them.
-- What is here touches no table: what to read out of a module, the questions
-- put to the compiler, and the decisions and the message over plain values.
--
-- Each rule keeps one table per fact: an obligation made and an obligation met
-- are different things, found in different packages, and the check is the join
-- between them.
-- "This module holds code nothing can read" is a third fact rather than a
-- column of either, and is read against both sides.
-- No keys beyond the row's own: a fact is a row, two instances in one module
-- are two rows, and there is nothing to overwrite.
--
-- Two halves of the join are threatened by generated code in different ways.
-- An instance written out in a module that also splices is still an instance,
-- so the obligation it makes is reported whatever else that module generates,
-- and what the module adds on top comes from the compiler, through
-- 'generatedInstances'.
-- Absence is the fragile half: a rule concludes once that no call is anywhere
-- in the test suite that meets them, and generated code there can make the
-- call, so each unmet obligation is put to the compiler first, through
-- 'anyGeneratesUseOf'.
module Hopinion.Check.Obligation
  ( obligatingInstances,
    instanceDecl,
    instanceAuthorOf,
    typesDeclared,
    combinatorCalls,
    moduleTemplateHaskell,
    testedIn,
    generatedInstances,
    generatedInstanceDecl,
    unmetTypeHeads,
    anyGeneratesUseOf,
    obligationMessage,
    obligationFix,
    genValidInstanceFix,
  )
where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Check.Obligation.Extract (templateHaskellOf, typeAppsOf)
import Hopinion.Check.Obligation.Fact
import Hopinion.Compiled (CompiledModules, couldGenerateUseOf)
import Hopinion.Facts.Decl
import Hopinion.Facts.Instance
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Package
import Hopinion.Facts.Place
import Hopinion.Hie (DeclaredInstance (..))
import Path (File, Path, Rel)

-- | The instances in this module of the classes an obligation names.
obligatingInstances :: NonEmpty Text -> ModuleContext -> [InstanceFact]
obligatingInstances classes ctx =
  [ i
  | i <- moduleContextInstances ctx,
    instanceFactClass i `elem` NE.toList classes
  ]

-- | The declaration an instance's finding is about, which is where a
-- suppression of it goes.
instanceDecl :: InstanceFact -> DeclName
instanceDecl inst = case instanceFactScope inst of
  ScopeKeyOfDecl _ d -> d
  ScopeKeyOfFile _ -> DeclName ""
  ScopeKeyOfImport _ _ -> DeclName ""

-- | Who wrote an instance the source shows: a person, if its body is one
-- somebody typed out, and otherwise a deriving declaration.
-- One the source does not show is Template Haskell's, which the rules record
-- themselves when the compiler names it.
--
-- The rules about laws keep it as a column of their own table of obligations
-- made, and ask only about the instances a person wrote: a derived instance
-- keeps the laws whenever the instances it was derived from do, so only a
-- written-out one makes a claim nothing has checked.
instanceAuthorOf :: InstanceFact -> InstanceAuthor
instanceAuthorOf inst = case instanceFactOrigin inst of
  InstanceOriginInstanceDecl _ -> InstanceAuthorPerson
  InstanceOriginStandaloneDeriving -> InstanceAuthorDeriving
  InstanceOriginDerivingStock -> InstanceAuthorDeriving
  InstanceOriginDerivingNewtype -> InstanceAuthorDeriving
  InstanceOriginDerivingAnyclass -> InstanceAuthorDeriving
  InstanceOriginDerivingVia _ -> InstanceAuthorDeriving
  InstanceOriginDerivingUnspecified -> InstanceAuthorDeriving

-- | The types a module declares in its source, which an instance Template
-- Haskell generated can be told apart by: one on a type the package wrote is
-- a choice the package made, where one on a type the splice generated too is
-- the generator's to test.
typesDeclared :: ModuleContext -> [TypeHead]
typesDeclared ctx =
  [ TypeHead (unDeclName (declFactName d))
  | d <- moduleContextDecls ctx,
    declaresType (declFactKind d)
  ]

-- | Whether a declaration of this kind declares a type an instance can be
-- about.
declaresType :: DeclKind -> Bool
declaresType = \case
  DeclKindData -> True
  DeclKindNewtype -> True
  DeclKindValue -> False
  DeclKindSignature -> False
  DeclKindTypeSynonym -> False
  DeclKindClass -> False
  DeclKindInstance -> False
  DeclKindPattern -> False
  DeclKindForeign -> False
  DeclKindAnnotation -> False
  DeclKindOther -> False

-- | The types this module calls the combinator at.
combinatorCalls :: Text -> ModuleContext -> [TypeHead]
combinatorCalls combinator ctx =
  [ typeAppFactHead ta
  | ModuleSyntaxParsed parsed _ <- [moduleContextSyntax ctx],
    ta <- typeAppsOf parsed,
    typeAppFactFunction ta == combinator
  ]

-- | How much of this module only the compiler can see.
-- A module that did not parse is one the obligation rules read nothing of.
moduleTemplateHaskell :: ModuleContext -> TemplateHaskellUse
moduleTemplateHaskell ctx = case moduleContextSyntax ctx of
  ModuleSyntaxParsed parsed _ -> templateHaskellOf parsed
  ModuleSyntaxFailed _ _ -> TemplateHaskellUseNone
  ModuleSyntaxNotHaskellSource -> TemplateHaskellUseNone

-- | Whose test suite meets a package's obligations.
--
-- A package with no gen package keeps its generators and its tests in its own
-- test suite, so that is where its obligations are met.
-- Asking for the gen package anyway would report every obligation of such a
-- package, however well it is tested, until the package is split in two.
testedIn :: PackageName -> GenPackage -> PackageName
testedIn pkg = \case
  GenPackage gen -> gen
  GenPackageNone _ -> pkg

-- | The instances of these classes a module declares that its source does
-- not, which the source cannot see and the compiler wrote down.
--
-- A module's interface lists what it declares however it came to declare it,
-- so subtracting what the source already recorded leaves exactly the
-- generated ones.
-- That relies on the source side having recorded every instance of these
-- classes it saw, derived ones included.
--
-- Every library module that uses Template Haskell at all is asked, since a
-- quasiquote generates instances as readily as a splice does, and
-- @persistLowerCase@ is the corpus's commonest source of unseeable instances.
-- What comes back is recorded beside what the source made, so the join, the
-- message and the suppression are the same code either way.
generatedInstances :: NonEmpty Text -> [DeclaredInstance] -> [(Text, TypeHead)] -> [(Text, TypeHead)]
generatedInstances classes declared recorded =
  [ (declaredInstanceClass i, TypeHead (declaredInstanceType i))
  | i <- declared,
    declaredInstanceClass i `elem` NE.toList classes,
    (declaredInstanceClass i, TypeHead (declaredInstanceType i)) `notElem` recorded
  ]

-- | A generated instance is at no line: which of the instances a splice
-- produced belongs to which part of it is what a @.hie@ file forgets, so it is
-- named by what it is instead, and its span is the whole file, which is where
-- a person would write a suppression of it.
generatedInstanceDecl :: Text -> TypeHead -> DeclName
generatedInstanceDecl cls th = DeclName (T.pack (unwords ["instance", T.unpack cls, T.unpack (unTypeHead th)]))

-- | The types, in the order they were first recorded, with every class the
-- obligation names and no call to the combinator at them.
--
-- Every class rather than any of them, because what the combinator checks is
-- the set together: @jsonSpec@ asserts that encoding then decoding gets the
-- value back, which is a claim about @ToJSON@ and @FromJSON@ jointly and is
-- not a claim a type with only one of them can make.
--
-- One type rather than one instance, because one call meets the obligation of
-- all of them: a second finding about the same type would be one whose
-- suppression a reader could only write by making the first one answer for
-- nothing.
--
-- The match is on the type head alone, which is deliberately lossy for the
-- reason 'Hopinion.Facts.Name.TypeHead' gives: @genValidSpec \@(Allowed (Set
-- Int))@ meets the obligation of every @Allowed@.
unmetTypeHeads :: NonEmpty Text -> [(Text, TypeHead)] -> [TypeHead] -> [TypeHead]
unmetTypeHeads classes made met =
  [ th
  | th <- nub (map snd made),
    all (\cls -> (cls, th) `elem` made) (NE.toList classes),
    th `notElem` met
  ]

-- | Whether any of these test modules could have generated a call to the
-- combinator at this type, which would make reporting it unsafe.
--
-- Asked only of the test modules that splice.
-- A quasiquote is not enough to doubt the conclusion: its expansion is a
-- function of a body written in the file, so a test suite whose only Template
-- Haskell is @[relfile|foo.txt|]@ is one whose calls are all written down.
-- Measured rather than assumed: treating quasiquotes as blinding silenced
-- every obligation the rules find on two corpus repositories, including ones
-- confirmed by hand as genuinely untested.
--
-- Short-circuiting, because the first test module whose generated code names
-- both is the whole answer and reading the rest is reading files for nothing.
anyGeneratesUseOf :: Text -> TypeHead -> [Path Rel File] -> CompiledModules -> IO Bool
anyGeneratesUseOf combinator th splicing compiled = case splicing of
  [] -> pure False
  (file : rest) -> do
    here <- couldGenerateUseOf combinator (unTypeHead th) file compiled
    if here then pure True else anyGeneratesUseOf combinator th rest compiled

-- | The home is in the message because the two cases want different things
-- done: one is a test to write, the other is a package to create first.
obligationMessage :: Text -> TypeHead -> PackageName -> GenPackage -> Text
obligationMessage combinator th pkg home =
  T.pack
    ( unwords
        ( [ "No",
            T.unpack combinator,
            concat ["@", T.unpack (unTypeHead th)]
          ]
            ++ case home of
              GenPackage gen -> ["in", concat [T.unpack (unPackageName gen), "'s test suite."]]
              GenPackageNone gen ->
                [ "in",
                  concat [T.unpack (unPackageName pkg), "'s test suite,"],
                  "and there is no",
                  T.unpack (unPackageName gen),
                  "package."
                ]
        )
    )

-- | Where the call that meets an obligation goes: the spec of the module the
-- instance is in, in the test suite that meets the package's obligations.
--
-- By the spec module's name rather than its file, because the name is what
-- the module says and the file depends on where the test suite keeps its
-- source.
--
-- The call is the combinator at the type, followed by whatever arguments the
-- combinator takes after it.
obligationFix :: Text -> TypeHead -> [String] -> String -> ModuleKey -> PackageName -> GenPackage -> String
obligationFix combinator th arguments from m pkg home =
  let moduleName = T.unpack (unModuleKey m)
      call = unwords (T.unpack combinator : concat ["@", T.unpack (unTypeHead th)] : arguments)
   in unwords
        [ "Add",
          quoted call,
          "from",
          from,
          "to",
          quoted (concat [moduleName, "Spec"]),
          "in the test suite of",
          concat [quoted (T.unpack (unPackageName (testedIn pkg home))), ","],
          "the spec for",
          concat [quoted moduleName, ","],
          "creating that module if it does not exist."
        ]

-- | Where a type that has no GenValid instance gets one, for an obligation
-- whose combinator needs one: beside the other generators of its module.
genValidInstanceFix :: TypeHead -> ModuleKey -> PackageName -> GenPackage -> String
genValidInstanceFix th m pkg home =
  let genModule = quoted (concat [T.unpack (unModuleKey m), ".Gen"])
   in unwords
        ( [ "If",
            quoted (T.unpack (unTypeHead th)),
            "has no GenValid instance, write one in",
            genModule
          ]
            ++ case home of
              GenPackage gen -> ["in the library of", concat [quoted (T.unpack (unPackageName gen)), "."]]
              GenPackageNone _ -> ["in the test suite of", concat [quoted (T.unpack (unPackageName pkg)), "."]]
        )

quoted :: String -> String
quoted s = concat ["`", s, "`"]
