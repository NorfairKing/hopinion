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

module Hopinion.Check.Project.GenValidSpecPerGenValid.Fact where

import Data.Text (Text)
import Database.Persist.TH
import Hopinion.Check.Obligation.Fact (TemplateHaskellUse)
import Hopinion.Facts.Component (ComponentKind)
import Hopinion.Facts.Name (DeclName, PackageName, TypeHead)
import Hopinion.Facts.Place (ModuleRef, Span)
import Hopinion.Store (StoredPath)

share
  [mkPersist sqlSettings, mkMigrate "genValidSpecMigration"]
  [persistLowerCase|
GenValidSpecMade
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    decl DeclName
    className Text
    typeHead TypeHead

GenValidSpecMet
    package PackageName
    kind ComponentKind
    typeHead TypeHead

GenValidSpecTemplateHaskell
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    file StoredPath
    use TemplateHaskellUse
|]
