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
    storedAnnotations,
    annotationsOfPackage,
    writeMeta,
    expectedModulesOf,
    storedOutcomes,
    metaOf,
  )
where

import Conduit (runConduit, (.|))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (NoLoggingT, runNoLoggingT)
import Control.Monad.Reader (runReaderT)
import Control.Monad.Trans.Resource (ResourceT, runResourceT)
import qualified Data.Conduit.List as CL
import Data.Functor.Identity (Identity (..))
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist
import Database.Persist.Sqlite
import Database.Persist.TH
import Hopinion.Facts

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
    component ComponentName
    name ModuleKey
    path RelPath
    kind ComponentKind
    outcome ParseOutcome
    Primary package component name
    deriving Show Eq

StoredExpectedModule
    package PackageName
    component ComponentName
    name ModuleKey
    Primary package component name
    deriving Show Eq

StoredAnnotation
    package PackageName
    component ComponentName
    module ModuleKey
    ordinal Int
    annotation AnnotationFact
    Primary package component module ordinal
    deriving Show Eq
|]

-- | A store on disk, migrated for the envelope and for every rule that brought
-- a schema.
--
-- Written without WAL, because a store written with it stays in WAL mode, and
-- reading a WAL database needs to create files beside it. A package's store
-- lives in the Nix store, where nothing can be created beside anything.
withStore :: [Migration] -> FilePath -> SqlPersistT (NoLoggingT (ResourceT IO)) a -> IO a
withStore migrations path act =
  runResourceT $
    runNoLoggingT $
      withSqliteConnInfo (withoutWal (mkSqliteConnectionInfo (T.pack path))) $
        runSqlConn $ do
          mapM_ runMigrationQuiet (envelopeMigration : migrations)
          act

-- | The same store with nowhere to put it, which is what the one-process run
-- uses. Running the layered path and the all-in-one path over the same code is
-- the whole reason the two can be asserted to agree.
withMemoryStore :: [Migration] -> SqlPersistT (NoLoggingT (ResourceT IO)) a -> IO a
withMemoryStore migrations = withStore migrations ":memory:"

-- | Copy everything out of another store into this one.
--
-- Every table, found by asking the other database what tables it has, so a rule
-- that brings a new one is merged without this knowing it exists.
--
-- Read through a second connection rather than through ATTACH. SQLite will not
-- attach inside a transaction, and persistent is always inside one, so the
-- first version of this deadlocked against the store it was reading. Two
-- connections also keep clear of the limit of ten attached databases, which
-- twenty-three packages would have walked straight into.
mergeStore :: FilePath -> SqlPersistT (NoLoggingT (ResourceT IO)) ()
mergeStore path = do
  incoming <- liftIO (readEverything path)
  mapM_ insertAll incoming
  where
    insertAll :: (Text, [[PersistValue]]) -> SqlPersistT (NoLoggingT (ResourceT IO)) ()
    insertAll (t, rows) = mapM_ (insertRow t) rows

    insertRow :: Text -> [PersistValue] -> SqlPersistT (NoLoggingT (ResourceT IO)) ()
    insertRow _ [] = pure ()
    insertRow t row =
      rawExecute
        ( T.concat
            [ "INSERT OR IGNORE INTO ",
              quoted t,
              " VALUES (",
              T.intercalate "," (replicate (length row) "?"),
              ")"
            ]
        )
        row

readEverything :: FilePath -> IO [(Text, [[PersistValue]])]
readEverything path =
  runResourceT $
    runNoLoggingT $
      withSqliteConnInfo (withoutWal (mkSqliteConnectionInfo (T.pack path))) $
        runReaderT $ do
          names <- rawSql "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name" []
          traverse (\(Single t) -> (,) t <$> allRows t) names

-- | A connection that only reads. Left to itself it sets journal_mode=WAL,
-- which is a write, and a package's store under Nix is in the store and read
-- only. Reading also runs outside a transaction, for the same reason: opening
-- one is a write.
withoutWal :: SqliteConnectionInfo -> SqliteConnectionInfo
withoutWal = runIdentity . walEnabled (const (Identity False))

allRows :: Text -> SqlPersistT (NoLoggingT (ResourceT IO)) [[PersistValue]]
allRows t = runConduit (rawQuery (T.concat ["SELECT * FROM ", quoted t]) [] .| CL.consume)

quoted :: Text -> Text
quoted t = T.concat ["\"", T.replace "\"" "\"\"" t, "\""]

writePackageEnvelope ::
  PackageName ->
  PackageRole ->
  RelPath ->
  [(ComponentName, ModuleKey)] ->
  SqlPersistT (NoLoggingT (ResourceT IO)) ()
writePackageEnvelope name role cabal expected = do
  repsert
    (StoredPackageKey name)
    StoredPackage {storedPackageName = name, storedPackageRole = role, storedPackageCabal = cabal}
  mapM_
    ( \(component, m) ->
        repsert
          (StoredExpectedModuleKey name component m)
          StoredExpectedModule
            { storedExpectedModulePackage = name,
              storedExpectedModuleComponent = component,
              storedExpectedModuleName = m
            }
    )
    expected

writeModuleEnvelope ::
  PackageName ->
  ComponentName ->
  ModuleKey ->
  RelPath ->
  ComponentKind ->
  ParseOutcome ->
  [AnnotationFact] ->
  SqlPersistT (NoLoggingT (ResourceT IO)) ()
writeModuleEnvelope pkg component name path kind outcome annotations = do
  repsert
    (StoredModuleKey pkg component name)
    StoredModule
      { storedModulePackage = pkg,
        storedModuleComponent = component,
        storedModuleName = name,
        storedModulePath = path,
        storedModuleKind = kind,
        storedModuleOutcome = outcome
      }
  mapM_
    ( \(i, a) ->
        repsert
          (StoredAnnotationKey pkg component name i)
          StoredAnnotation
            { storedAnnotationPackage = pkg,
              storedAnnotationComponent = component,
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

-- | Every suppression in the store, which is what the project phase judges.
storedAnnotations :: SqlPersistT (NoLoggingT (ResourceT IO)) [AnnotationFact]
storedAnnotations =
  map (storedAnnotationAnnotation . entityVal)
    <$> selectList [] [Asc StoredAnnotationPackage, Asc StoredAnnotationModule, Asc StoredAnnotationOrdinal]

-- | What a package's cabal file says its components hold, by component, since
-- @Main@ is declared by every one that has a @main-is@ and covering one of them
-- is not covering the others.
expectedModulesOf :: PackageName -> SqlPersistT (NoLoggingT (ResourceT IO)) [(ComponentName, ModuleKey)]
expectedModulesOf name =
  map ((\m -> (storedExpectedModuleComponent m, storedExpectedModuleName m)) . entityVal)
    <$> selectList
      [StoredExpectedModulePackage ==. name]
      [Asc StoredExpectedModuleComponent, Asc StoredExpectedModuleName]

-- | Every module that could not be read, which the project phase treats as an
-- error rather than as a module with nothing in it.
storedOutcomes :: SqlPersistT (NoLoggingT (ResourceT IO)) [(PackageName, ComponentName, ModuleKey, RelPath, ParseOutcome)]
storedOutcomes = do
  ms <- selectList [] [Asc StoredModulePackage, Asc StoredModuleComponent, Asc StoredModuleName]
  pure
    [ ( storedModulePackage m,
        storedModuleComponent m,
        storedModuleName m,
        storedModulePath m,
        storedModuleOutcome m
      )
    | Entity _ m <- ms
    ]

metaOf :: SqlPersistT (NoLoggingT (ResourceT IO)) [StoredMeta]
metaOf = map entityVal <$> selectList [] []

-- | Only this package's suppressions, which is what the package phase judges.
annotationsOfPackage :: PackageName -> SqlPersistT (NoLoggingT (ResourceT IO)) [AnnotationFact]
annotationsOfPackage pkg =
  map (storedAnnotationAnnotation . entityVal)
    <$> selectList
      [StoredAnnotationPackage ==. pkg]
      [Asc StoredAnnotationModule, Asc StoredAnnotationOrdinal]

writeMeta :: SqlPersistT (NoLoggingT (ResourceT IO)) ()
writeMeta =
  repsert
    (StoredMetaKey (formatVersionInt currentFormatVersion))
    StoredMeta
      { storedMetaFormatVersion = formatVersionInt currentFormatVersion,
        storedMetaToolVersion = toolVersionText currentToolVersion
      }
