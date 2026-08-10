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

-- | The fact store: what one package's phase leaves behind for the phases that
-- can see further.
--
-- A database rather than a file of records, because what the later phases do
-- with facts is join them. One table per fact, owned by the rule that writes
-- it, so a rule brings its own schema the way it brings its own check.
--
-- Every table keys on the package and module it came from rather than on a
-- generated id, which is what makes combining stores a copy: ids from two
-- packages would collide, names never do. That is also why 'mergeStore' needs
-- to know no rule's schema at all.
module Hopinion.Store
  ( withStore,
    withMemoryStore,
    mergeStore,
    StoredPackage (..),
    StoredModule (..),
    StoredExpectedModule (..),
    StoredAnnotation (..),
    StoredMeta (..),
    envelopeMigration,
    writePackageEnvelope,
    writeModuleEnvelope,
    packageNames,
    packageRoleOf,
    packageCabalOf,
    packagePairs,
    modulesOf,
    annotationsOf,
    expectedModulesOf,
    storedOutcomes,
    metaOf,
  )
where

import Control.Monad.Logger (NoLoggingT, runNoLoggingT)
import Control.Monad.Trans.Resource (ResourceT, runResourceT)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist
import Database.Persist.Sqlite
import Database.Persist.TH
import Hopinion.Facts
import Hopinion.Rule.Id

-- | The envelope's own tables. What every rule can rely on being there, and
-- what no rule has to write: which packages and modules were read, what the
-- cabal file claims, and every suppression, whatever level it names.
--
-- Suppressions are one opaque column rather than a spread of them, because
-- nothing queries into one: the matcher folds over them in Haskell, and the
-- relational shape is for facts rules join on.
share
  [mkPersist sqlSettings, mkMigrate "envelopeMigration"]
  [persistLowerCase|
StoredMeta
    formatVersion Int
    toolVersion Text
    Primary formatVersion
    deriving Show Eq

StoredPackage
    name PackageName
    role PackageRole
    cabal RelPath
    Primary name
    deriving Show Eq

StoredModule
    package PackageName
    name ModuleKey
    path RelPath
    component ComponentKind
    outcome ParseOutcome
    Primary package name
    deriving Show Eq

StoredExpectedModule
    package PackageName
    name ModuleKey
    Primary package name
    deriving Show Eq

StoredAnnotation
    package PackageName
    module ModuleKey
    ordinal Int
    annotation AnnotationFact
    Primary package module ordinal
    deriving Show Eq
|]

-- | A store on disk, migrated for the envelope and for every rule that brought
-- a schema.
withStore :: [Migration] -> FilePath -> (SqlPersistT (NoLoggingT (ResourceT IO)) a) -> IO a
withStore migrations path act =
  runResourceT $
    runNoLoggingT $
      withSqliteConn (T.pack path) $
        runSqlConn $ do
          mapM_ runMigrationQuiet (envelopeMigration : migrations)
          act

-- | The same store with nowhere to put it, which is what the one-process run
-- uses. Running the layered path and the all-in-one path over the same code is
-- the whole reason the two can be asserted to agree.
withMemoryStore :: [Migration] -> (SqlPersistT (NoLoggingT (ResourceT IO)) a) -> IO a
withMemoryStore migrations = withStore migrations ":memory:"

-- | Copy everything out of another store into this one.
--
-- Every table, found by asking the database what tables it has, so a rule that
-- brings a new one is merged without this knowing it exists. Attaching one at a
-- time also keeps clear of SQLite's limit of ten attached databases, which
-- twenty-three packages would otherwise walk straight into.
mergeStore :: FilePath -> SqlPersistT (NoLoggingT (ResourceT IO)) ()
mergeStore path = do
  rawExecute (T.concat ["ATTACH DATABASE '", T.pack path, "' AS incoming"]) []
  tables <- rawSql "SELECT name FROM incoming.sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%'" []
  mapM_ copyTable [t | Single t <- tables]
  rawExecute "DETACH DATABASE incoming" []
  where
    copyTable :: Text -> SqlPersistT (NoLoggingT (ResourceT IO)) ()
    copyTable t =
      rawExecute (T.concat ["INSERT OR IGNORE INTO main.", quoted t, " SELECT * FROM incoming.", quoted t]) []

    quoted t = T.concat ["\"", T.replace "\"" "\"\"" t, "\""]

writePackageEnvelope ::
  PackageName ->
  PackageRole ->
  RelPath ->
  [ModuleKey] ->
  SqlPersistT (NoLoggingT (ResourceT IO)) ()
writePackageEnvelope name role cabal expected = do
  repsert
    (StoredPackageKey name)
    StoredPackage {storedPackageName = name, storedPackageRole = role, storedPackageCabal = cabal}
  mapM_
    ( \m ->
        repsert
          (StoredExpectedModuleKey name m)
          StoredExpectedModule {storedExpectedModulePackage = name, storedExpectedModuleName = m}
    )
    expected

writeModuleEnvelope ::
  PackageName ->
  ModuleKey ->
  RelPath ->
  ComponentKind ->
  ParseOutcome ->
  [AnnotationFact] ->
  SqlPersistT (NoLoggingT (ResourceT IO)) ()
writeModuleEnvelope pkg name path component outcome annotations = do
  repsert
    (StoredModuleKey pkg name)
    StoredModule
      { storedModulePackage = pkg,
        storedModuleName = name,
        storedModulePath = path,
        storedModuleComponent = component,
        storedModuleOutcome = outcome
      }
  mapM_
    ( \(i, a) ->
        repsert
          (StoredAnnotationKey pkg name i)
          StoredAnnotation
            { storedAnnotationPackage = pkg,
              storedAnnotationModule = name,
              storedAnnotationOrdinal = i,
              storedAnnotationAnnotation = a
            }
    )
    (zip [0 ..] annotations)

packageNames :: SqlPersistT (NoLoggingT (ResourceT IO)) [PackageName]
packageNames = map (storedPackageName . entityVal) <$> selectList [] [Asc StoredPackageName]

packageRoleOf :: PackageName -> SqlPersistT (NoLoggingT (ResourceT IO)) (Maybe PackageRole)
packageRoleOf name = fmap storedPackageRole <$> get (StoredPackageKey name)

packageCabalOf :: PackageName -> SqlPersistT (NoLoggingT (ResourceT IO)) (Maybe RelPath)
packageCabalOf name = fmap storedPackageCabal <$> get (StoredPackageKey name)

-- | Which package tests which. A gen package is named after the package it
-- generates for, and that convention is the whole of this.
packagePairs :: SqlPersistT (NoLoggingT (ResourceT IO)) [PackagePair]
packagePairs = do
  names <- packageNames
  mains <- map (storedPackageName . entityVal) <$> selectList [StoredPackageRole ==. RoleMain] [Asc StoredPackageName]
  pure
    [ PackagePair
        { packagePairMain = m,
          packagePairGen =
            let g = PackageName (T.concat [packageNameText m, "-gen"])
             in if g `elem` names then GenPackage g else NoGenPackage
        }
    | m <- mains
    ]

modulesOf :: PackageName -> SqlPersistT (NoLoggingT (ResourceT IO)) [StoredModule]
modulesOf name =
  map entityVal <$> selectList [StoredModulePackage ==. name] [Asc StoredModuleName]

annotationsOf :: SqlPersistT (NoLoggingT (ResourceT IO)) [AnnotationFact]
annotationsOf =
  map (storedAnnotationAnnotation . entityVal)
    <$> selectList [] [Asc StoredAnnotationPackage, Asc StoredAnnotationModule, Asc StoredAnnotationOrdinal]

expectedModulesOf :: PackageName -> SqlPersistT (NoLoggingT (ResourceT IO)) [ModuleKey]
expectedModulesOf name =
  map (storedExpectedModuleName . entityVal)
    <$> selectList [StoredExpectedModulePackage ==. name] [Asc StoredExpectedModuleName]

-- | Every module that could not be read, which the project phase treats as an
-- error rather than as a module with nothing in it.
storedOutcomes :: SqlPersistT (NoLoggingT (ResourceT IO)) [(PackageName, ModuleKey, ParseOutcome)]
storedOutcomes = do
  ms <- selectList [] [Asc StoredModulePackage, Asc StoredModuleName]
  pure [(storedModulePackage m, storedModuleName m, storedModuleOutcome m) | Entity _ m <- ms]

metaOf :: SqlPersistT (NoLoggingT (ResourceT IO)) [StoredMeta]
metaOf = map entityVal <$> selectList [] []
