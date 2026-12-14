{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Hopinion.Check.Project.PersistSpecPerPersistField.Fact where

import Data.Text (Text)
import Database.Persist.TH
import Hopinion.Check.Obligation.Fact (InstanceAuthor, TemplateHaskellUse)
import Hopinion.Facts.Component (ComponentKind)
import Hopinion.Facts.Name (DeclName, PackageName, TypeHead)
import Hopinion.Facts.Place (ModuleRef, Span)
import Hopinion.Store (StoredPath)

share
  [mkPersist sqlSettings, mkMigrate "persistSpecMigration"]
  [persistLowerCase|
PersistSpecMade
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    decl DeclName
    className Text
    typeHead TypeHead
    author InstanceAuthor

PersistSpecMet
    package PackageName
    kind ComponentKind
    typeHead TypeHead

PersistSpecTemplateHaskell
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    file StoredPath
    use TemplateHaskellUse

PersistSpecTypeWritten
    package PackageName
    typeHead TypeHead
|]
