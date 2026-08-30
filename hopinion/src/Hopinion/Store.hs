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
{-# LANGUAGE TypeApplications #-}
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
  ( Carry,
    Query,
    withStore,
    withMemoryStore,
    mergeStore,
    StoredPackage (..),
    StoredModule (..),
    StoredExpectedModule (..),
    StoredAnnotation (..),
    StoredMeta (..),
    -- | The envelope's columns, so that a rule can join what it wrote against
    -- what it can rely on being there, and its keys, so that a caller can write
    -- a row into a table the envelope keys itself.
    EntityField (..),
    Key (..),
    envelopeMigration,
    writePackageEnvelope,
    writeModuleEnvelope,
    packageNames,
    genPackageFor,
    storedModules,
    storedAnnotations,
    annotationsOfPackage,
    writeMeta,
    expectedModulesOf,
    writtenByAnotherVersion,
    storedFormatOf,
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
import Database.Esqueleto.Experimental
import Database.Persist.Sqlite (SqliteConnectionInfo, mkSqliteConnectionInfo, walEnabled, withSqliteConnInfo)
import Database.Persist.TH
import Hopinion.Facts

-- | Writing to the store, and reading from it. Named so that a rule's signature
-- says which of the two it is doing without naming a backend.
type Carry = SqlPersistT (NoLoggingT (ResourceT IO)) ()

type Query a = SqlPersistT (NoLoggingT (ResourceT IO)) a

-- | The envelope's own tables. What every rule can rely on being there, and
-- what no rule has to write: which packages and modules were read, what the
-- cabal file claims, and every suppression, whatever level it names.
--
-- The first four are keyed on what they are about, because they are indexes: a
-- package is read once, a module is read once, and a second row for either is a
-- mistake worth hearing about. Those are written with an insert rather than an
-- upsert so that the mistake is heard. The stamp is the exception, and
-- 'writeMeta' says why.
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
withStore :: [Migration] -> FilePath -> Query a -> IO a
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
withMemoryStore :: [Migration] -> Query a -> IO a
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
-- | Copy everything out of another store into this one, or say which of its
-- tables this one has nowhere to put.
--
-- Checked before a row is copied rather than discovered on one. A rule brings
-- its own table, so a store written by an executable that has a rule this one
-- does not is a store with a table this one never created, and inserting into
-- it fails inside SQLite saying @no such table@: a sentence about a name nobody
-- chose, from a run that has not written its report yet.
--
-- Turning a rule off no longer reaches here, because a store is migrated for
-- every rule its executable has rather than for the ones a run makes. What is
-- left is two different executables over one set of facts, which is a thing to
-- say plainly rather than to crash on.
mergeStore :: FilePath -> Query [Text]
mergeStore path = do
  incoming <- liftIO (readEverything path)
  here <- tableNames
  case [incomingTableName t | t <- incoming, incomingTableName t `notElem` here] of
    [] -> do
      mapM_ insertAll incoming
      pure []
    missing ->
      pure
        [ T.concat
            [ "The facts in ",
              T.pack path,
              " hold ",
              T.intercalate ", " missing,
              ", which this build of hopinion has no rule for and so no table for.",
              " The package outputs and this run were made by different executables."
            ]
        ]
  where
    insertAll :: IncomingTable -> Carry
    insertAll t = mapM_ (insertRow t) (incomingTableRows t)

    insertRow :: IncomingTable -> [PersistValue] -> Carry
    insertRow t row =
      rawExecute
        ( T.concat
            [ "INSERT OR IGNORE INTO ",
              quoted (incomingTableName t),
              " (",
              T.intercalate "," (map quoted (incomingTableColumns t)),
              ") VALUES (",
              T.intercalate "," (replicate (length row) "?"),
              ")"
            ]
        )
        row

-- | One table of another store, named column by column so that the row a fact
-- arrives as is not the row it is written as.
data IncomingTable = IncomingTable
  { incomingTableName :: !Text,
    incomingTableColumns :: ![Text],
    incomingTableRows :: ![[PersistValue]]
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
readEverything :: FilePath -> IO [IncomingTable]
readEverything path =
  runResourceT $
    runNoLoggingT $
      withSqliteConnInfo (withoutWal (mkSqliteConnectionInfo (T.pack path))) $
        runReaderT $ do
          names <- rawSql "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name" []
          traverse (\(Single t) -> tableOf t) names

-- | Every table this store has, which is what an incoming one is measured
-- against.
tableNames :: Query [Text]
tableNames =
  map unSingle
    <$> rawSql "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%'" []

-- | The format a store says it was written in, or nothing when it does not say.
--
-- Asked over its own connection and before anything is merged, because a merge
-- copies a store column by column and a store from another format has columns
-- this one has never heard of. Left until after the merge, the answer arrives
-- as a SQLite error naming a column rather than as the sentence the stamp
-- exists to produce, and the stamp is the only part of this that a person can
-- act on.
storedFormatOf :: FilePath -> IO (Maybe Int)
storedFormatOf path =
  runResourceT $
    runNoLoggingT $
      withSqliteConnInfo (withoutWal (mkSqliteConnectionInfo (T.pack path))) $
        runReaderT $ do
          stamped <-
            rawSql
              "SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'stored_meta'"
              []
          case (stamped :: [Single Text]) of
            [] -> pure Nothing
            _ -> do
              versions <- rawSql "SELECT format_version FROM stored_meta ORDER BY format_version LIMIT 1" []
              pure (case versions of Single v : _ -> Just v; [] -> Nothing)

tableOf :: Text -> Query IncomingTable
tableOf t = do
  columns <- filter (/= "id") <$> columnsOf t
  rows <- rowsOf t columns
  pure IncomingTable {incomingTableName = t, incomingTableColumns = columns, incomingTableRows = rows}

-- | What a table's columns are called, asked of the database rather than known,
-- so that a rule bringing a new table is merged without this learning that it
-- exists.
--
-- A table with no columns is not a table, so it is a failure rather than an
-- empty answer. Read the other way, a name this could not read would be a
-- table quietly not merged, which is a rule's facts quietly missing, which for
-- an obligation rule is a finding against code that is perfectly fine. Every
-- other silent hole in this store has cost a false positive already.
columnsOf :: Text -> Query [Text]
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

rowsOf :: Text -> [Text] -> Query [[PersistValue]]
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
  Carry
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
  ParseOutcome ->
  [AnnotationFact] ->
  Carry
writeModuleEnvelope pkg ref path outcome annotations = do
  insertKey
    (StoredModuleKey pkg ref)
    StoredModule
      { storedModulePackage = pkg,
        storedModuleModuleRef = ref,
        storedModulePath = path,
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

packageNames :: Query [PackageName]
packageNames =
  map unValue
    <$> select
      ( do
          p <- from (table @StoredPackage)
          orderBy [asc (p ^. StoredPackageName)]
          pure (p ^. StoredPackageName)
      )

-- | Where a test satisfying an obligation from this package has to live.
--
-- A gen package tests itself. A main package is tested by the gen package named
-- after it, and one with no such package has nowhere for the test to go. That
-- naming convention is the whole of the pairing, so this asks after one package
-- rather than building a table of every pair in the repository to scan.
genPackageFor :: PackageName -> Query GenPackage
genPackageFor pkg = do
  role <-
    fmap unValue
      <$> selectOne
        ( do
            p <- from (table @StoredPackage)
            where_ (p ^. StoredPackageName ==. val pkg)
            pure (p ^. StoredPackageRole)
        )
  case role of
    Just RoleGen -> pure (GenPackage pkg)
    Just RoleMain -> generatorPackageNamed (genNameOf pkg)
    -- A package the store never heard of has no facts, so it has made no
    -- obligation that needs a home. The name is still the name it would have.
    Nothing -> pure (NoGenPackage (genNameOf pkg))

genNameOf :: PackageName -> PackageName
genNameOf pkg = PackageName (T.concat [packageNameText pkg, "-gen"])

generatorPackageNamed :: PackageName -> Query GenPackage
generatorPackageNamed gen =
  maybe (NoGenPackage gen) (GenPackage . unValue)
    <$> selectOne
      ( do
          p <- from (table @StoredPackage)
          where_ (p ^. StoredPackageName ==. val gen)
          pure (p ^. StoredPackageName)
      )

-- | Every module the store knows about, which is what tells the project phase
-- both what to look for a build's output for and which modules could not be
-- read.
storedModules :: Query [StoredModule]
storedModules =
  map entityVal
    <$> select
      ( do
          m <- from (table @StoredModule)
          orderBy [asc (m ^. StoredModulePackage), asc (m ^. StoredModuleModuleRef)]
          pure m
      )

-- | Every suppression in the store, which is what the project phase judges.
storedAnnotations :: Query [AnnotationFact]
storedAnnotations =
  map unValue
    <$> select
      ( do
          a <- from (table @StoredAnnotation)
          orderBy
            [ asc (a ^. StoredAnnotationPackage),
              asc (a ^. StoredAnnotationModuleRef),
              asc (a ^. StoredAnnotationId)
            ]
          pure (a ^. StoredAnnotationAnnotation)
      )

-- | Only this package's suppressions, which is what the package phase judges.
annotationsOfPackage :: PackageName -> Query [AnnotationFact]
annotationsOfPackage pkg =
  map unValue
    <$> select
      ( do
          a <- from (table @StoredAnnotation)
          where_ (a ^. StoredAnnotationPackage ==. val pkg)
          orderBy [asc (a ^. StoredAnnotationModuleRef), asc (a ^. StoredAnnotationId)]
          pure (a ^. StoredAnnotationAnnotation)
      )

-- | What a package's cabal file says its components hold, by component, since
-- @Main@ is declared by every one that has a @main-is@ and covering one of them
-- is not covering the others.
expectedModulesOf :: PackageName -> Query [ModuleRef]
expectedModulesOf name =
  map unValue
    <$> select
      ( do
          e <- from (table @StoredExpectedModule)
          where_ (e ^. StoredExpectedModulePackage ==. val name)
          orderBy [asc (e ^. StoredExpectedModuleModuleRef)]
          pure (e ^. StoredExpectedModuleModuleRef)
      )

-- | Whether anything in here was written in a format that is not this one's.
--
-- The project phase runs on stores other processes wrote, so this is the
-- question the stamp exists to answer, and it is asked of the rows rather than
-- of a list of them in Haskell.
--
-- A merged store holds one row per format it was written in, because that is
-- what the stamp is keyed on, so a foreign store shows up here as a second row
-- rather than as a value to compare. That keying is why the tool's own version
-- cannot live here as well: a second store's differing tool version at this
-- same format is a row the merge has nowhere to put.
writtenByAnotherVersion :: Query Bool
writtenByAnotherVersion =
  not . null
    <$> select
      ( do
          m <- from (table @StoredMeta)
          where_ (m ^. StoredMetaFormatVersion !=. val (formatVersionInt currentFormatVersion))
          limit 1
          pure (m ^. StoredMetaFormatVersion)
      )

-- | An upsert, unlike everything else the envelope writes, because the project
-- phase stamps its own store and then merges stores that each carry a stamp of
-- their own. Writing the same stamp twice is what that path does rather than a
-- mistake to hear about.
writeMeta :: Carry
writeMeta =
  repsert
    (StoredMetaKey (formatVersionInt currentFormatVersion))
    StoredMeta {storedMetaFormatVersion = formatVersionInt currentFormatVersion}
