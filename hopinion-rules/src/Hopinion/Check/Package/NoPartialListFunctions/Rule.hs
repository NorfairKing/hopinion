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

module Hopinion.Check.Package.NoPartialListFunctions.Rule (rule) where

import Control.Monad.IO.Class (liftIO)
import Data.List (find, intercalate)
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
import Hopinion.Facts.Suppression (nonEmptyText)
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

-- | A function that fails on an input its type permits, by what it fails on.
--
-- 'Data.List.NonEmpty.head' and its siblings are not here: they are total, and
-- they are what the fix asks for.
-- Indexing a NonEmpty is as partial as indexing a list, so its @!!@ is.
data Partial
  = PartialOnList !ListFunction
  | PartialOnText !TextModule !TextFunction
  | PartialNonEmptyIndex

data ListFunction
  = ListFunctionHead
  | ListFunctionTail
  | ListFunctionInit
  | ListFunctionLast
  | ListFunctionIndex
  | ListFunctionGenericIndex
  deriving stock (Enum, Bounded)

data TextModule
  = TextModuleStrict
  | TextModuleLazy
  deriving stock (Enum, Bounded)

data TextFunction
  = TextFunctionHead
  | TextFunctionTail
  | TextFunctionInit
  | TextFunctionLast
  deriving stock (Enum, Bounded)

allPartials :: [Partial]
allPartials =
  concat
    [ map PartialOnList [minBound .. maxBound],
      [PartialOnText m f | m <- [minBound .. maxBound], f <- [minBound .. maxBound]],
      [PartialNonEmptyIndex]
    ]

-- | The module that defines a function rather than one that exports it, since
-- that is what the compiler records.
-- As the compiler hopinion is built with defines them, because that is the
-- only compiler whose files it can read.
partialModule :: Partial -> Text
partialModule = \case
  PartialOnList ListFunctionGenericIndex -> "GHC.Internal.Data.OldList"
  PartialOnList ListFunctionHead -> "GHC.Internal.List"
  PartialOnList ListFunctionTail -> "GHC.Internal.List"
  PartialOnList ListFunctionInit -> "GHC.Internal.List"
  PartialOnList ListFunctionLast -> "GHC.Internal.List"
  PartialOnList ListFunctionIndex -> "GHC.Internal.List"
  PartialOnText m _ -> T.pack (textModuleName m)
  PartialNonEmptyIndex -> "Data.List.NonEmpty"

partialName :: Partial -> Text
partialName =
  T.pack . \case
    PartialOnList f -> listFunctionName f
    PartialOnText _ f -> textFunctionName f
    PartialNonEmptyIndex -> "!!"

listFunctionName :: ListFunction -> String
listFunctionName = \case
  ListFunctionHead -> "head"
  ListFunctionTail -> "tail"
  ListFunctionInit -> "init"
  ListFunctionLast -> "last"
  ListFunctionIndex -> "!!"
  ListFunctionGenericIndex -> "genericIndex"

textFunctionName :: TextFunction -> String
textFunctionName = \case
  TextFunctionHead -> "head"
  TextFunctionTail -> "tail"
  TextFunctionInit -> "init"
  TextFunctionLast -> "last"

textModuleName :: TextModule -> String
textModuleName = \case
  TextModuleStrict -> "Data.Text"
  TextModuleLazy -> "Data.Text.Lazy"

-- | Which partial function a resolved name is, if it is one.
partialOf :: ResolvedName -> Maybe Partial
partialOf rn =
  find
    (\p -> partialModule p == resolvedNameModule rn && partialName p == resolvedNameName rn)
    allPartials

-- | What a partial function fails on, for the finding's message.
partialOn :: Partial -> String
partialOn = \case
  PartialOnList _ -> "a list"
  PartialOnText TextModuleStrict _ -> "a Text"
  PartialOnText TextModuleLazy _ -> "a lazy Text"
  PartialNonEmptyIndex -> "a NonEmpty"

-- | What to do instead of one partial function, one sentence per line.
partialFix :: Partial -> [String]
partialFix p =
  let noError :: String
      noError = "If the enclosing function has no answer for the missing case, make it return a `Maybe`; never use `error` or `undefined` there."
      byKey :: String
      byKey = "Where the values are looked up by a key rather than a position, keep them in a `Map` and use `lookup` from `Data.Map`."
      nonEmpty :: String -> String
      nonEmpty f = unwords ["Where the list can never be empty, give it the type `NonEmpty` and use", code f, "from `Data.List.NonEmpty`."]
      outOfRange :: String
      outOfRange = "and handle the `Nothing` it gives for an index out of range."
   in case p of
        PartialOnList ListFunctionHead ->
          [ "Replace `head` with a `case` on the list that handles `[]`, or with `listToMaybe` and handle its `Nothing`.",
            nonEmpty "head",
            noError
          ]
        PartialOnList ListFunctionTail ->
          [ "Replace `tail` with `drop 1` where an empty result for an empty list is fine, or with a `case` on the list that handles `[]`.",
            nonEmpty "tail",
            noError
          ]
        PartialOnList ListFunctionInit ->
          [ "Replace `init` with a `case` on `unsnoc` from `Data.List` that handles `Nothing`.",
            nonEmpty "init",
            noError
          ]
        PartialOnList ListFunctionLast ->
          [ "Replace `last` with a `case` on `unsnoc` from `Data.List` that handles `Nothing`.",
            nonEmpty "last",
            noError
          ]
        PartialOnList ListFunctionIndex ->
          [ unwords ["Replace `xs !! i` with `xs !? i`, with `!?` from `Data.List`,", outOfRange],
            byKey,
            noError
          ]
        PartialOnList ListFunctionGenericIndex ->
          [ unwords ["Replace `genericIndex xs n` with `if n < 0 then Nothing else listToMaybe (genericDrop n xs)`,", outOfRange],
            byKey,
            noError
          ]
        PartialOnText m f ->
          let fromModule :: String -> String
              fromModule g = unwords [code g, "from", code (textModuleName m)]
              first :: String
              first = case f of
                TextFunctionHead ->
                  unwords ["Replace `head` with a `case` on", fromModule "uncons", "that handles `Nothing`."]
                TextFunctionTail ->
                  unwords ["Replace `tail` with", fromModule "drop 1", "where an empty result for an empty Text is fine, or with a `case` on", fromModule "uncons", "that handles `Nothing`."]
                TextFunctionInit ->
                  unwords ["Replace `init` with", fromModule "dropEnd 1", "where an empty result for an empty Text is fine, or with a `case` on", fromModule "unsnoc", "that handles `Nothing`."]
                TextFunctionLast ->
                  unwords ["Replace `last` with a `case` on", fromModule "unsnoc", "that handles `Nothing`."]
           in [first, noError]
        PartialNonEmptyIndex ->
          [ unwords ["Replace `xs !! i` with `toList xs !? i`, with `toList` from `Data.List.NonEmpty` and `!?` from `Data.List`,", outOfRange],
            byKey,
            noError
          ]

-- | Code in an instruction, quoted the way the rule's fix quotes it.
code :: String -> String
code s = concat ["`", s, "`"]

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
    | c <- candidatesOf (S.fromList (map partialName allPartials)) ctx exprs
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
        [ findingFor c partial
        | (c, names) <- resolved,
          Just partial <- [listToMaybe (mapMaybe partialOf names)]
        ]
    )

findingFor :: PartialListCandidate -> Partial -> Finding
findingFor c partial =
  let ref = partialListCandidateModuleRef c
   in Finding
        { findingRule = ruleId rule,
          findingScope = maybe (ScopeKeyOfFile ref) (ScopeKeyOfDecl ref) (partialListCandidateDecl c),
          findingSpan = partialListCandidateSpan c,
          findingMessage = T.pack (unwords ["The partial", T.unpack (partialListCandidateName c), "on", concat [partialOn partial, "."]]),
          findingFix = nonEmptyText (T.pack (intercalate "\n" (partialFix partial)))
        }
