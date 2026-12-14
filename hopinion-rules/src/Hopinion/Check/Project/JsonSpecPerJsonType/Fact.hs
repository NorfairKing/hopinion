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

module Hopinion.Check.Project.JsonSpecPerJsonType.Fact where

import Data.Text (Text)
import Database.Persist.TH
import Hopinion.Check.Obligation.Fact (InstanceAuthor, TemplateHaskellUse)
import Hopinion.Facts.Component (ComponentKind)
import Hopinion.Facts.Name (DeclName, PackageName, TypeHead)
import Hopinion.Facts.Place (ModuleRef, Span)
import Hopinion.Store (StoredPath)

share
  [mkPersist sqlSettings, mkMigrate "jsonSpecMigration"]
  [persistLowerCase|
JsonSpecMade
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    decl DeclName
    className Text
    typeHead TypeHead
    author InstanceAuthor

JsonSpecMet
    package PackageName
    kind ComponentKind
    typeHead TypeHead

JsonSpecTemplateHaskell
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    file StoredPath
    use TemplateHaskellUse

JsonSpecTypeWritten
    package PackageName
    typeHead TypeHead
|]
