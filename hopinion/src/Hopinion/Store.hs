{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The fact store: what one package's phase leaves behind for the phases that
-- can see further.
--
-- A database rather than a file of records, because what the later phases do
-- with facts is join them. One table per fact, owned by the rule that writes
-- it, so a rule brings its own schema the way it brings its own check.
--
-- A fact is a row rather than a keyed entry. There is nothing to key one on:
-- two instances in one module are two facts, and inventing an ordinal to tell
-- them apart is inventing a way to get it wrong. The one that was got wrong is
-- worth naming: keying a fact on its package and module meant that two
-- components with a module called Main had one fact overwrite the other, and
-- the rule reported a call that was written down as missing.
--
-- What the natural keys bought was a merge that copies rows, since identifiers
-- SQLite chose in one store mean nothing in another. 'mergeStore' leaves them
-- behind instead, so a fact arrives as a new row, and it still needs to know no
-- rule's schema at all.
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
import Control.Exception (throwIO)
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
-- The first four are keyed on what they are about, because they are indexes: a
-- package is read once, a module is read once, and a second row for either is a
-- mistake worth hearing about. They are written with an insert rather than an
-- upsert so that the mistake is heard.
--
-- Suppressions are not an index. A module has as many as it has, so they are
-- rows, and rows have nothing to collide on.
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
    moduleRef ModuleRef
    path RelPath
    kind ComponentKind
    outcome ParseOutcome
    Primary package moduleRef
    deriving Show Eq

StoredExpectedModule
    package PackageName
    moduleRef ModuleRef
    Primary package moduleRef
    deriving Show Eq

StoredAnnotation
    package PackageName
    moduleRef ModuleRef
    annotation AnnotationFact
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
    insertAll :: Table -> SqlPersistT (NoLoggingT (ResourceT IO)) ()
    insertAll t = mapM_ (insertRow t) (tableRows t)

    insertRow :: Table -> [PersistValue] -> SqlPersistT (NoLoggingT (ResourceT IO)) ()
    insertRow t row =
      rawExecute
        ( T.concat
            [ "INSERT OR IGNORE INTO ",
              quoted (tableName t),
              " (",
              T.intercalate "," (map quoted (tableColumns t)),
              ") VALUES (",
              T.intercalate "," (replicate (length row) "?"),
              ")"
            ]
        )
        row

-- | One table of another store, named column by column so that the row a fact
-- arrives as is not the row it is written as.
data Table = Table
  { tableName :: !Text,
    tableColumns :: ![Text],
    tableRows :: ![[PersistValue]]
  }

-- | Everything in another store, minus the row identifiers.
--
-- A fact is a row rather than a keyed entry, so its identifier is the one
-- SQLite gave it and means nothing outside the store it was written in. Copying
-- it would make two packages' facts collide on numbers neither of them chose,
-- which is what the composite natural keys used to exist to avoid. Leaving it
-- out lets each row arrive as a new one, which is what appending means.
--
-- Insert or ignore, still: package stores are disjoint by construction, and the
-- one row every store holds is the format stamp, which the project phase reads
-- to refuse a store written by another version of the tool.
readEverything :: FilePath -> IO [Table]
readEverything path =
  runResourceT $
    runNoLoggingT $
      withSqliteConnInfo (withoutWal (mkSqliteConnectionInfo (T.pack path))) $
        runReaderT $ do
          names <- rawSql "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name" []
          traverse (\(Single t) -> tableOf t) names

tableOf :: Text -> SqlPersistT (NoLoggingT (ResourceT IO)) Table
tableOf t = do
  columns <- filter (/= "id") <$> columnsOf t
  rows <- rowsOf t columns
  pure Table {tableName = t, tableColumns = columns, tableRows = rows}

-- | What a table's columns are called, asked of the database rather than known,
-- so that a rule bringing a new table is merged without this learning that it
-- exists.
--
-- A table with no columns is not a table, so it is a failure rather than an
-- empty answer. Read the other way, a name this could not read would be a
-- table quietly not merged, which is a rule's facts quietly missing, which for
-- an obligation rule is a finding against code that is perfectly fine. Every
-- other silent hole in this store has cost a false positive already.
columnsOf :: Text -> SqlPersistT (NoLoggingT (ResourceT IO)) [Text]
columnsOf t = do
  rows <- runConduit (rawQuery (T.concat ["PRAGMA table_info(", quoted t, ")"]) [] .| CL.consume)
  let named = [name | (_ : PersistText name : _) <- rows]
  if length named == length rows && not (null named)
    then pure named
    else
      liftIO
        ( throwIO
            ( userError
                ( unwords
                    [ "Could not read the columns of",
                      T.unpack t,
                      "in a store being merged, so its rows would have been dropped in silence."
                    ]
                )
            )
        )

rowsOf :: Text -> [Text] -> SqlPersistT (NoLoggingT (ResourceT IO)) [[PersistValue]]
rowsOf _ [] = pure []
rowsOf t columns =
  runConduit
    ( rawQuery
        (T.concat ["SELECT ", T.intercalate "," (map quoted columns), " FROM ", quoted t])
        []
        .| CL.consume
    )

-- | A connection that only reads. Left to itself it sets journal_mode=WAL,
-- which is a write, and a package's store under Nix is in the store and read
-- only. Reading also runs outside a transaction, for the same reason: opening
-- one is a write.
withoutWal :: SqliteConnectionInfo -> SqliteConnectionInfo
withoutWal = runIdentity . walEnabled (const (Identity False))

quoted :: Text -> Text
quoted t = T.concat ["\"", T.replace "\"" "\"\"" t, "\""]

writePackageEnvelope ::
  PackageName ->
  PackageRole ->
  RelPath ->
  [ModuleRef] ->
  SqlPersistT (NoLoggingT (ResourceT IO)) ()
writePackageEnvelope name role cabal expected = do
  insertKey
    (StoredPackageKey name)
    StoredPackage {storedPackageName = name, storedPackageRole = role, storedPackageCabal = cabal}
  mapM_
    ( \ref ->
        insertKey
          (StoredExpectedModuleKey name ref)
          StoredExpectedModule
            { storedExpectedModulePackage = name,
              storedExpectedModuleModuleRef = ref
            }
    )
    expected

writeModuleEnvelope ::
  PackageName ->
  ModuleRef ->
  RelPath ->
  ComponentKind ->
  ParseOutcome ->
  [AnnotationFact] ->
  SqlPersistT (NoLoggingT (ResourceT IO)) ()
writeModuleEnvelope pkg ref path kind outcome annotations = do
  insertKey
    (StoredModuleKey pkg ref)
    StoredModule
      { storedModulePackage = pkg,
        storedModuleModuleRef = ref,
        storedModulePath = path,
        storedModuleKind = kind,
        storedModuleOutcome = outcome
      }
  mapM_
    ( \a ->
        insert_
          StoredAnnotation
            { storedAnnotationPackage = pkg,
              storedAnnotationModuleRef = ref,
              storedAnnotationAnnotation = a
            }
    )
    annotations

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
  map entityVal <$> selectList [StoredModulePackage ==. name] [Asc StoredModuleModuleRef]

-- | Every suppression in the store, which is what the project phase judges.
storedAnnotations :: SqlPersistT (NoLoggingT (ResourceT IO)) [AnnotationFact]
storedAnnotations =
  map (storedAnnotationAnnotation . entityVal)
    <$> selectList [] [Asc StoredAnnotationPackage, Asc StoredAnnotationModuleRef, Asc StoredAnnotationId]

-- | What a package's cabal file says its components hold, by component, since
-- @Main@ is declared by every one that has a @main-is@ and covering one of them
-- is not covering the others.
expectedModulesOf :: PackageName -> SqlPersistT (NoLoggingT (ResourceT IO)) [ModuleRef]
expectedModulesOf name =
  map (storedExpectedModuleModuleRef . entityVal)
    <$> selectList
      [StoredExpectedModulePackage ==. name]
      [Asc StoredExpectedModuleModuleRef]

-- | Every module that could not be read, which the project phase treats as an
-- error rather than as a module with nothing in it.
storedOutcomes :: SqlPersistT (NoLoggingT (ResourceT IO)) [(PackageName, ModuleRef, RelPath, ParseOutcome)]
storedOutcomes = do
  ms <- selectList [] [Asc StoredModulePackage, Asc StoredModuleModuleRef]
  pure
    [ (storedModulePackage m, storedModuleModuleRef m, storedModulePath m, storedModuleOutcome m)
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
      [Asc StoredAnnotationModuleRef, Asc StoredAnnotationId]

writeMeta :: SqlPersistT (NoLoggingT (ResourceT IO)) ()
writeMeta =
  repsert
    (StoredMetaKey (formatVersionInt currentFormatVersion))
    StoredMeta
      { storedMetaFormatVersion = formatVersionInt currentFormatVersion,
        storedMetaToolVersion = toolVersionText currentToolVersion
      }
