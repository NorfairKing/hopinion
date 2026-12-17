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

module Hopinion.Check.Package.StrictAccumulator.Rule (rule) where

import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.Maybe (catMaybes, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import GHC.Hs (GhcPs, LHsExpr)
import Hopinion.Check.Package.StrictAccumulator.Extract
import Hopinion.Check.Package.StrictAccumulator.Fact
import Hopinion.Compiled (CompiledModules, compiledModuleOf, sourceRangeOfSpan)
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression (nonEmptyText)
import Hopinion.Hie (CompiledModule, EvidenceUse (..), ResolvedName (..), SourceRange, compiledModuleEvidenceAt, compiledModuleNamesAt)
import Hopinion.Parse (ParsedModule)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)
import Hopinion.Store

-- | This rule's table, defined here because this rule is the only thing that
-- writes it and the only thing that reads it.
--
-- One row per use of a fold by name.
-- Which function the name is, and which monoid a @foldMap@ folds into, are
-- answered from the module's @.hie@ file, which the module phase does not
-- have.
-- How the module imports the fold, and the module a replacement comes from,
-- are answered from the parse, which the package phase does not have.
share
  [mkPersist sqlSettings, mkMigrate "strictAccumulatorMigration"]
  [persistLowerCase|
FoldSite
    package PackageName
    moduleRef ModuleRef
    file StoredPath
    span Span
    decl DeclName Maybe
    name Text
    qualifier Text Maybe
    originModule Text Maybe
    originQualifier Text Maybe
    originListed Bool
    alternativeModule Text Maybe
    alternativeQualifier Text Maybe
    alternativeListed Bool
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsStrictAccumulator",
      ruleText = "Fold strictly: foldl' for foldl, and foldMap' into Sum, Product, Min or Max.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = strictAccumulatorMigration,
              packageCheckCarry = ModuleCarryOverNodes carry,
              packageCheckFindings = findings
            }
    }

carry :: PackageName -> ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> Carry
carry pkg ctx parsed exprs =
  mapM_
    ( \u ->
        insert_
          FoldSite
            { foldSitePackage = pkg,
              foldSiteModuleRef = moduleContextRef ctx,
              foldSiteFile = StoredPath (moduleContextPath ctx),
              foldSiteSpan = lazyFoldUseSpan u,
              foldSiteDecl = lazyFoldUseDecl u,
              foldSiteName = lazyFoldName (lazyFoldUseFold u),
              foldSiteQualifier = lazyFoldUseQualifier u,
              foldSiteOriginModule = importOfModule <$> lazyFoldUseOrigin u,
              foldSiteOriginQualifier = lazyFoldUseOrigin u >>= importOfQualifier,
              foldSiteOriginListed = maybe False isListed (lazyFoldUseOrigin u),
              foldSiteAlternativeModule = importOfModule <$> lazyFoldUseAlternative u,
              foldSiteAlternativeQualifier = lazyFoldUseAlternative u >>= importOfQualifier,
              foldSiteAlternativeListed = maybe False isListed (lazyFoldUseAlternative u)
            }
    )
    (lazyFoldUsesOf ctx parsed exprs)

isListed :: ImportOf -> Bool
isListed i = case importOfList i of
  ImportListOpen -> False
  ImportListExplicit -> True

importOfColumns :: Maybe Text -> Maybe Text -> Bool -> Maybe ImportOf
importOfColumns m qualifier listed =
  ( \name ->
      ImportOf
        { importOfModule = name,
          importOfQualifier = qualifier,
          importOfList = if listed then ImportListExplicit else ImportListOpen
        }
  )
    <$> m

-- | Every left fold the compiler says is one of the lazy ones, and every
-- @foldMap@ it says folds into one of the monoids that keep only a number.
--
-- No @.hie@ file is read for a module that writes neither, since reading one
-- costs more than parsing its module did.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg compiled = do
  sites <-
    map entityVal
      <$> select
        ( do
            r <- from (table @FoldSite)
            where_ (r ^. FoldSitePackage ==. val pkg)
            orderBy [asc (r ^. FoldSiteModuleRef), asc (r ^. FoldSiteId)]
            pure r
        )
  judged <-
    liftIO
      ( traverse
          ( \site -> do
              c <- compiledModuleOf (unStoredPath (foldSiteFile site)) compiled
              pure (findingFor site c)
          )
          sites
      )
  pure (findingsResult (catMaybes judged))

-- | What a finding says, and the one instruction for its case.
data Judgement = Judgement
  { judgementMessage :: !String,
    judgementFix :: ![String]
  }

-- | The finding for one use, when the compiler says the name is a lazy fold.
findingFor :: FoldSite -> CompiledModule -> Maybe Finding
findingFor site c = do
  fold <- lazyFoldNamed (foldSiteName site)
  let range :: SourceRange
      range = sourceRangeOfSpan (foldSiteSpan site)
  let use :: Use
      use =
        Use
          { useFold = fold,
            useQualifier = foldSiteQualifier site,
            useOrigin = importOfColumns (foldSiteOriginModule site) (foldSiteOriginQualifier site) (foldSiteOriginListed site),
            useAlternative = importOfColumns (foldSiteAlternativeModule site) (foldSiteAlternativeQualifier site) (foldSiteAlternativeListed site)
          }
  judgement <- judgementFor use (compiledModuleNamesAt c range) (compiledModuleEvidenceAt c range)
  let ref :: ModuleRef
      ref = foldSiteModuleRef site
  pure
    Finding
      { findingRule = ruleId rule,
        findingFix = nonEmptyText (T.stripEnd (T.pack (unlines (judgementFix judgement)))),
        findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (foldSiteDecl site),
        findingSpan = foldSiteSpan site,
        findingMessage = T.pack (judgementMessage judgement)
      }

-- | One use of a fold, as the parse saw it.
data Use = Use
  { useFold :: !LazyFold,
    useQualifier :: !(Maybe Text),
    useOrigin :: !(Maybe ImportOf),
    useAlternative :: !(Maybe ImportOf)
  }

-- | What to say about a use, given the names and the instances the compiler
-- recorded at it, or Nothing when it is not a lazy fold.
judgementFor :: Use -> [ResolvedName] -> [EvidenceUse] -> Maybe Judgement
judgementFor use names evidence =
  let name :: Text
      name = lazyFoldName (useFold use)
      leftFold :: Maybe Judgement
      leftFold = do
        resolved <- find (isLazyLeftFold name) names
        pure
          Judgement
            { judgementMessage = unwords [T.unpack name, "builds up a lazy accumulator."],
              judgementFix = leftFoldFix use resolved evidence
            }
      foldMapInto :: Maybe Judgement
      foldMapInto = do
        resolved <- find isLibraryFoldMap names
        monoid <- numericMonoidOf evidence
        pure
          Judgement
            { judgementMessage = unwords ["foldMap into", T.unpack monoid, "builds up a lazy accumulator."],
              judgementFix = foldMapFix use resolved
            }
   in case useFold use of
        LazyFoldl -> leftFold
        LazyFoldl1 -> leftFold
        LazyFoldlWithKey -> leftFold
        LazyFoldMap -> foldMapInto

-- | What to write instead of a lazy left fold: the same name with a prime,
-- from the same module, except for a @foldl1@ other than @Data.Foldable1@'s,
-- whose primed version is as partial as it is, so it is replaced by a strict
-- fold from the first element after a @case@ that handles the empty case.
leftFoldFix :: Use -> ResolvedName -> [EvidenceUse] -> [String]
leftFoldFix use resolved evidence =
  let m :: Text
      m = resolvedNameModule resolved
      onList :: Bool
      onList = m == "GHC.Internal.List" || (m == foldableModule && any isListFoldable evidence)
      applied :: String
      applied = code (unwords [written use, "f xs"])
      fromFirst :: String
      fromFirst = concat ["that handles `[]` and gives ", code "foldl' f x rest", " for ", code "x : rest"]
   in case useFold use of
        LazyFoldl1
          | m == "Data.Foldable1" -> sameModuleFix use resolved
          | onList ->
              [ concat
                  [ "Replace ",
                    applied,
                    " with a `case` on `xs` ",
                    fromFirst,
                    ", with ",
                    code "foldl'",
                    " from the Prelude."
                  ]
              ]
          | m == foldableModule ->
              [ concat
                  [ "Replace ",
                    applied,
                    " with a `case` on `toList xs` ",
                    fromFirst,
                    ", with ",
                    code "toList",
                    " from ",
                    concat [code "Data.Foldable", "."]
                  ]
              ]
          | otherwise -> unconsFix use
        LazyFoldl -> sameModuleFix use resolved
        LazyFoldlWithKey -> sameModuleFix use resolved
        LazyFoldMap -> sameModuleFix use resolved

-- | Replace a @foldl1@ of text, bytes or a vector with a strict fold from the
-- first element, after a @case@ on the @uncons@ of the same module.
unconsFix :: Use -> [String]
unconsFix use =
  let qualifier :: Maybe Text
      qualifier = maybe (useQualifier use) importOfQualifier (useOrigin use)
      functions :: String
      functions = unwords [code "uncons", "and", code "foldl'"]
      source :: String
      source = case useOrigin use of
        Just origin -> unwords ["from", concat [code (T.unpack (importOfModule origin)), "."]]
        Nothing -> unwords ["from the same module as", concat [code (written use), "."]]
   in concat
        [ "Replace ",
          code (unwords [written use, "f xs"]),
          " with a `case` on ",
          code (unwords [writtenAs qualifier "uncons", "xs"]),
          " that handles `Nothing` and gives ",
          code (unwords [writtenAs qualifier "foldl'", "f x rest"]),
          " for ",
          code "Just (x, rest)",
          ", with ",
          functions,
          " ",
          source
        ]
        : maybe [] (addedTo functions) (useOrigin use)

-- | What to write instead of a @foldMap@ into a number: base's is replaced
-- by @foldMap'@ from @Data.Foldable@, which the Prelude does not export, and
-- vector's by the one beside it.
foldMapFix :: Use -> ResolvedName -> [String]
foldMapFix use resolved =
  if resolvedNameModule resolved == foldableModule
    then replaceWith use "foldMap'" "Data.Foldable" (useAlternative use)
    else sameModuleFix use resolved

-- | Replace a fold with the same name with a prime, from the module it comes
-- from.
--
-- Where the imports do not tell which module that is, an unqualified
-- @foldl@ of base comes from the Prelude or from a module that exports the
-- same @foldl'@ as the Prelude does.
sameModuleFix :: Use -> ResolvedName -> [String]
sameModuleFix use resolved =
  let primed :: Text
      primed = T.pack (concat [T.unpack (lazyFoldName (useFold use)), "'"])
      unknownSource :: String
      unknownSource = case useQualifier use of
        Nothing | resolvedNameModule resolved == foldableModule -> ", which the Prelude exports."
        _ -> concat [" from the same module as ", code (written use), "."]
   in case useOrigin use of
        Just origin -> replaceWith use primed (importOfModule origin) (Just origin)
        Nothing ->
          [ concat
              [ "Replace ",
                code (written use),
                " with ",
                code (writtenAs (useQualifier use) primed),
                unknownSource
              ]
          ]

-- | Replace a fold with a function from a module, written through the given
-- import of that module, or through a new one when there is none.
replaceWith :: Use -> Text -> Text -> Maybe ImportOf -> [String]
replaceWith use replacement m = \case
  Just i ->
    concat
      [ "Replace ",
        code (written use),
        " with ",
        code (writtenAs (importOfQualifier i) replacement),
        " from ",
        concat [code (T.unpack m), "."]
      ]
      : addedTo (code (T.unpack replacement)) i
  Nothing ->
    [ concat
        [ "Replace ",
          code (written use),
          " with ",
          code (T.unpack replacement),
          " from ",
          concat [code (T.unpack m), "."]
        ],
      concat
        [ "Import it with ",
          concat [code (unwords ["import", T.unpack m, concat ["(", T.unpack replacement, ")"]]), "."]
        ]
    ]

-- | The fold as the source wrote it.
written :: Use -> String
written use = writtenAs (useQualifier use) (lazyFoldName (useFold use))

writtenAs :: Maybe Text -> Text -> String
writtenAs qualifier name = case qualifier of
  Just q -> concat [T.unpack q, ".", T.unpack name]
  Nothing -> T.unpack name

-- | Code in an instruction, quoted the way the rule's fix quotes it.
code :: String -> String
code s = concat ["`", s, "`"]

-- | The module base defines @Foldable@ and its methods in, as the compiler
-- hopinion is built with names it.
foldableModule :: Text
foldableModule = "GHC.Internal.Data.Foldable"

-- | Whether the compiler handed over base's @Foldable@ instance for lists.
isListFoldable :: EvidenceUse -> Bool
isListFoldable use =
  evidenceUseInstance use
    == Just
      ResolvedName
        { resolvedNameModule = foldableModule,
          resolvedNameName = "$fFoldableList"
        }

-- | Whether a name is a library's lazy left fold of this name.
--
-- By the module that defines it, because the name alone is also conduit's
-- strict one, a project's own, and a local variable that happens to share it.
isLazyLeftFold :: Text -> ResolvedName -> Bool
isLazyLeftFold name resolved =
  resolvedNameName resolved == name
    && resolvedNameModule resolved `elem` lazyLeftFoldModules

-- | The modules of base, containers, unordered-containers, text, bytestring
-- and vector that define a left fold without a prime, all of which are lazy
-- in their accumulator.
--
-- The defining modules, which is what a @.hie@ file names, rather than the
-- ones a fold is imported from.
-- Each exactly, because a project can define its own module under the same
-- hierarchy.
lazyLeftFoldModules :: [Text]
lazyLeftFoldModules =
  [ "GHC.Internal.Data.Foldable",
    "GHC.Internal.List",
    "Data.Foldable1",
    "Data.Map.Internal",
    "Data.IntMap.Internal",
    "Data.Set.Internal",
    "Data.IntSet.Internal",
    "Data.HashMap.Internal",
    "Data.Text",
    "Data.Text.Lazy",
    "Data.ByteString",
    "Data.ByteString.Char8",
    "Data.ByteString.Lazy",
    "Data.ByteString.Lazy.Char8",
    "Data.ByteString.Short.Internal",
    "Data.Vector",
    "Data.Vector.Generic",
    "Data.Vector.Primitive",
    "Data.Vector.Storable",
    "Data.Vector.Strict",
    "Data.Vector.Unboxed"
  ]

-- | The monoid a fold was handed, when it is one that keeps only a number.
--
-- A fixed list of the monoids that do, rather than every monoid but the lazy
-- ones: @foldMap'@ into a list is quadratic, and a project's own monoid is
-- more often one that grows than not.
--
-- By the instance the compiler chose rather than by the type it was chosen
-- for, because a @.hie@ file can write that type as any synonym of it.
numericMonoidOf :: [EvidenceUse] -> Maybe Text
numericMonoidOf uses =
  listToMaybe
    [ monoid
    | use <- uses,
      Just inst <- [evidenceUseInstance use],
      (numericInstance, monoid) <- numericMonoidInstances,
      inst == numericInstance
    ]

-- | The @Monoid@ instances of the monoids that keep only a number, by their
-- dictionary functions, with the name of the monoid each is for.
numericMonoidInstances :: [(ResolvedName, Text)]
numericMonoidInstances =
  [ ( ResolvedName
        { resolvedNameModule = "GHC.Internal.Data.Semigroup.Internal",
          resolvedNameName = "$fMonoidSum"
        },
      "Sum"
    ),
    ( ResolvedName
        { resolvedNameModule = "GHC.Internal.Data.Semigroup.Internal",
          resolvedNameName = "$fMonoidProduct"
        },
      "Product"
    ),
    ( ResolvedName
        { resolvedNameModule = "Data.Semigroup",
          resolvedNameName = "$fMonoidMin"
        },
      "Min"
    ),
    ( ResolvedName
        { resolvedNameModule = "Data.Semigroup",
          resolvedNameName = "$fMonoidMax"
        },
      "Max"
    )
  ]

-- | Whether a name is base's or vector's @foldMap@, each of which has a
-- @foldMap'@ to replace it with.
--
-- Not a project's own @foldMap@, which need not have one.
isLibraryFoldMap :: ResolvedName -> Bool
isLibraryFoldMap resolved =
  resolvedNameName resolved == "foldMap"
    && resolvedNameModule resolved `elem` foldMapModules

-- | The modules of base and vector that define a @foldMap@, as a @.hie@ file
-- names them.
foldMapModules :: [Text]
foldMapModules =
  [ foldableModule,
    "Data.Vector",
    "Data.Vector.Generic",
    "Data.Vector.Primitive",
    "Data.Vector.Storable",
    "Data.Vector.Strict",
    "Data.Vector.Unboxed"
  ]

-- | Add names to an import, when it lists the names it brings in.
addedTo :: String -> ImportOf -> [String]
addedTo names i = case importOfList i of
  ImportListOpen -> []
  ImportListExplicit ->
    [ concat
        [ "Add ",
          names,
          " to the import list of ",
          concat [code (T.unpack (importOfModule i)), "."]
        ]
    ]
