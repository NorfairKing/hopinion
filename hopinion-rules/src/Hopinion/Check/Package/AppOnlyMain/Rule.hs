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

module Hopinion.Check.Package.AppOnlyMain.Rule (rule, StrayAppDeclFact (..), StrayAppModuleFact (..)) where

import qualified Data.Text as T
import Database.Esqueleto.Experimental
import Database.Persist.TH
import Hopinion.Check.Package.AppOnlyMain.Extract
import Hopinion.Check.Package.AppOnlyMain.Fact
import Hopinion.Compiled (CompiledModules)
import Hopinion.Facts.Component
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Place
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Prose (proseBeside)

-- | This rule's tables, defined here because this rule is the only thing that
-- writes them and the only thing that reads them.
--
-- One row per declaration rather than one per module, because each is its own
-- thing to move and therefore its own thing to suppress.
-- A module that is not the executable's main module is one row of the other
-- table instead of a row per declaration in it: the whole module is the one
-- thing to move.
-- A declaration carries the function its program starts in, since
-- @-main-is@ can make that something other than @main@, and that function
-- doing work is a different complaint from a declaration beside it.
--
-- The kind is a column rather than a filter at write time, so that what the
-- store holds is what the module said and the rule's question is asked in one
-- place.
share
  [mkPersist sqlSettings, mkMigrate "strayAppDeclMigration"]
  [persistLowerCase|
StrayAppDeclFact
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    decl DeclName
    entry DeclName
    deriving Show Eq

StrayAppModuleFact
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    deriving Show Eq
|]

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "HsAppOnlyMain",
      ruleText = "An executable's own source is one main module holding only main = theRealMain.",
      ruleWhy = $(proseBeside "why.txt"),
      ruleFix = $(proseBeside "fix.txt"),
      ruleImpl =
        RuleImplPackage
          PackageCheck
            { packageCheckMigration = strayAppDeclMigration,
              packageCheckCarry = ModuleCarryFromContext carry,
              packageCheckFindings = findings
            }
    }

-- | The main-is module is told apart from the other modules of its component
-- by its role rather than its name, which @-main-is@ can make anything.
carry :: PackageName -> ModuleContext -> Carry
carry pkg ctx = case moduleContextRole ctx of
  ModuleRoleEntryPoint entry ->
    mapM_
      insert_
      [ StrayAppDeclFact
          { strayAppDeclFactPackage = pkg,
            strayAppDeclFactModuleRef = moduleContextRef ctx,
            strayAppDeclFactKind = moduleContextComponent ctx,
            strayAppDeclFactSpan = strayAppDeclSpan d,
            strayAppDeclFactDecl = strayAppDeclName d,
            strayAppDeclFactEntry = entry
          }
      | ModuleSyntaxParsed parsed _ <- [moduleContextSyntax ctx],
        d <- strayAppDeclsOf entry ctx parsed
      ]
  ModuleRoleOther ->
    insert_
      StrayAppModuleFact
        { strayAppModuleFactPackage = pkg,
          strayAppModuleFactModuleRef = moduleContextRef ctx,
          strayAppModuleFactKind = moduleContextComponent ctx,
          strayAppModuleFactSpan = wholeFileSpan (moduleContextPath ctx)
        }

-- | Everything this package's executables hold beyond their one line.
--
-- Nothing here asks the compiler anything: a declaration in the wrong place is
-- one that is written down, and where it is written is all of this.
findings :: PackageName -> CompiledModules -> Query CheckResult
findings pkg _ = do
  modules <-
    select
      ( do
          s <- from (table @StrayAppModuleFact)
          where_ (s ^. StrayAppModuleFactPackage ==. val pkg)
          where_ (s ^. StrayAppModuleFactKind ==. val ComponentKindApp)
          orderBy [asc (s ^. StrayAppModuleFactModuleRef)]
          pure s
      )
  decls <-
    select
      ( do
          s <- from (table @StrayAppDeclFact)
          where_ (s ^. StrayAppDeclFactPackage ==. val pkg)
          where_ (s ^. StrayAppDeclFactKind ==. val ComponentKindApp)
          orderBy [asc (s ^. StrayAppDeclFactModuleRef), asc (s ^. StrayAppDeclFactId)]
          pure s
      )
  pure
    ( findingsResult
        ( map (moduleFindingFor . entityVal) modules
            ++ map (declFindingFor . entityVal) decls
        )
    )

moduleFindingFor :: StrayAppModuleFact -> Finding
moduleFindingFor s =
  let ref = strayAppModuleFactModuleRef s
   in Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (moduleFix (strayAppModuleFactPackage s) (moduleRefModule ref)),
          findingScope = ScopeKeyOfFile ref,
          findingSpan = strayAppModuleFactSpan s,
          findingMessage =
            T.concat
              [ "A module beside the main module: ",
                unModuleKey (moduleRefModule ref),
                "."
              ]
        }

-- | Which of the two things went wrong is read off the declaration, because
-- the function the program starts in is the one declaration that is allowed to
-- be there and therefore the one whose presence is not the complaint.
declFindingFor :: StrayAppDeclFact -> Finding
declFindingFor s =
  let ref = strayAppDeclFactModuleRef s
      decl = strayAppDeclFactDecl s
      entry = strayAppDeclFactEntry s
   in Finding
        { findingRule = ruleId rule,
          findingFix = fixLines (declFix (strayAppDeclFactPackage s) (moduleRefModule ref) decl entry),
          findingScope = ScopeKeyOfDecl ref decl,
          findingSpan = strayAppDeclFactSpan s,
          findingMessage =
            if decl == entry
              then T.concat ["This ", unDeclName entry, " does more than name the real main."]
              else
                T.concat
                  [ "A declaration beside ",
                    unDeclName entry,
                    ": ",
                    unDeclName decl,
                    "."
                  ]
        }

moduleFix :: PackageName -> ModuleKey -> [String]
moduleFix pkg m =
  [ unwords
      [ "Move",
        quoted (T.unpack (unModuleKey m)),
        "from the executable's `other-modules` to the `exposed-modules` of the library of",
        concat [quoted (T.unpack (unPackageName pkg)), ","],
        "in package.yaml if the package uses hpack, adding a library if there is none."
      ],
    dependOnLibrary
  ]

-- | The function the program starts in is told how to become one line, and
-- any other declaration is told to leave.
declFix :: PackageName -> ModuleKey -> DeclName -> DeclName -> [String]
declFix pkg m decl entry =
  let library :: String
      library = unwords ["the library of", concat [quoted (T.unpack (unPackageName pkg)), ","], "adding a library if there is none"]
      entryName = T.unpack (unDeclName entry)
   in if decl == entry
        then
          [ unwords
              [ "Move what",
                quoted entryName,
                "does into an `IO ()` function, such as `runServer`, exposed from a module of",
                concat [library, ","],
                "and define",
                quoted entryName,
                "as that function alone:",
                concat [quoted (unwords [entryName, "=", "runServer"]), "."]
              ],
            unwords ["Leave", quoted (T.unpack (unModuleKey m)), "with only its header, an import of that function, and", concat [quoted entryName, "."]],
            dependOnLibrary
          ]
        else
          [ unwords
              [ "Move",
                quoted (T.unpack (unDeclName decl)),
                "out of",
                quoted (T.unpack (unModuleKey m)),
                "into a module of",
                concat [library, ","],
                "together with what it uses from",
                concat [quoted (T.unpack (unModuleKey m)), "."]
              ],
            unwords
              [ "Leave",
                quoted (T.unpack (unModuleKey m)),
                "with only its header, an import of the library function",
                quoted entryName,
                "is defined as, and",
                quoted entryName,
                "defined as that function alone."
              ],
            dependOnLibrary
          ]

dependOnLibrary :: String
dependOnLibrary = "Make the executable depend on the library if it does not already."

quoted :: String -> String
quoted s = concat ["`", s, "`"]
