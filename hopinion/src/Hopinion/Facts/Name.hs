{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the things in a repository are called.
--
-- Every one is a newtype rather than a type synonym, so that a module name
-- cannot be passed where a declaration name is wanted, and so that the one
-- place which parses each of them is the only place that can make one.
module Hopinion.Facts.Name
  ( RelPath (..),
    relPathText,
    parseRelPath,
    ModuleKey (..),
    DeclName (..),
    PackageName (..),
    ComponentName (..),
    TypeHead (..),
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Path ()
import Data.Validity.Text ()
import Database.Persist (PersistField (..))
import Database.Persist.Sql (PersistFieldSql (..), SqlType (..))
import GHC.Generics (Generic)
import Path (File, Path, Rel, parseRelFile, toFilePath)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData)
import Web.PathPieces (PathPiece)

-- | A file, always inside the repository under analysis, never absolute and
-- never a directory.
--
-- Typed rather than textual because every path in a fact is joined out of two
-- halves, and doing that with strings produced things like @hopinion/.@ that
-- name nothing and render as nothing. A package directory can no longer be
-- passed where a file is wanted, which is the mistake that produced it.
newtype RelPath = RelPath {relPathFile :: Path Rel File}
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec RelPath)

instance Validity RelPath

relPathText :: RelPath -> Text
relPathText = T.pack . toFilePath . relPathFile

parseRelPath :: Text -> Maybe RelPath
parseRelPath t = RelPath <$> parseRelFile (T.unpack t)

-- A path is stored as the text it renders to, and read back through the same
-- parser every other path goes through, so a row that is not a relative file
-- path fails at the boundary rather than inside a rule.
instance PersistField RelPath where
  toPersistValue = toPersistValue . relPathText
  fromPersistValue v = do
    t <- fromPersistValue v
    maybe (Left "not a repository-relative file path") Right (parseRelPath t)

instance PersistFieldSql RelPath where
  sqlType _ = SqlString

instance HasCodec RelPath where
  codec =
    named "RelPath" $
      bimapCodec
        (maybe (Left "not a repository-relative file path") Right . parseRelPath)
        relPathText
        codec

newtype ModuleKey = ModuleKey {moduleKeyText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql)
  deriving (FromJSON, ToJSON) via (Autodocodec ModuleKey)

instance Validity ModuleKey

instance HasCodec ModuleKey where
  codec = named "ModuleKey" (dimapCodec ModuleKey moduleKeyText codec)

newtype DeclName = DeclName {declNameText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql)
  deriving (FromJSON, ToJSON) via (Autodocodec DeclName)

instance Validity DeclName

instance HasCodec DeclName where
  codec = named "DeclName" (dimapCodec DeclName declNameText codec)

-- | The web instances are not decoration and not a leftover. A package is keyed
-- on its name in the store, and persistent generates that key as a newtype
-- deriving all three, so stripping them from here fails the quasi-quoter rather
-- than anything a person can see. The four names beside this one are in no
-- natural key and carry none of them.
newtype PackageName = PackageName {packageNameText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql, PathPiece, ToHttpApiData, FromHttpApiData)
  deriving (FromJSON, ToJSON) via (Autodocodec PackageName)

instance Validity PackageName

instance HasCodec PackageName where
  codec = named "PackageName" (dimapCodec PackageName packageNameText codec)

-- | A component's own name, as the cabal file spells it: @lib@ for a library,
-- and the declared name for a sub-library, executable, test suite or benchmark.
--
-- What makes a module identifiable. A module name does not: every @main-is@
-- component has a module called @Main@, so a package with an executable and a
-- test suite has two of them, and a package with four test suites has four.
-- They are different files with different contents, and keying anything on the
-- module name alone lets one of them stand in for the others.
newtype ComponentName = ComponentName {componentNameText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql)
  deriving (FromJSON, ToJSON) via (Autodocodec ComponentName)

-- | No colon, which is true of every name cabal will accept and of the one this
-- tool writes for a main library. It is said here because a module's identity
-- is stored as @component:module@ in one column, and the colon that separates
-- the halves has to be the first one.
instance Validity ComponentName where
  validate cn =
    mconcat
      [ genericValidate cn,
        declare "the name holds no colon" (not (T.isInfixOf ":" (componentNameText cn)))
      ]

instance HasCodec ComponentName where
  codec = named "ComponentName" (dimapCodec ComponentName componentNameText codec)

-- | The head type constructor, applied arguments dropped. Matching on the head
-- answers "is this type tested at all" rather than "is this instantiation
-- tested", which is the question the obligation engine wants.
newtype TypeHead = TypeHead {typeHeadText :: Text}
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving newtype (PersistField, PersistFieldSql)
  deriving (FromJSON, ToJSON) via (Autodocodec TypeHead)

instance Validity TypeHead

instance HasCodec TypeHead where
  codec = named "TypeHead" (dimapCodec TypeHead typeHeadText codec)
