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
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Hopinion.Check.Project.SettingsDocsGoldenPerHasParser.Fact where

import Data.Text (Text)
import Database.Persist.TH
import Hopinion.Check.Obligation.Fact (TemplateHaskellUse)
import Hopinion.Facts.Component (ComponentKind)
import Hopinion.Facts.Name (DeclName, PackageName, TypeHead)
import Hopinion.Facts.Place (ModuleRef, Span)
import Hopinion.Store (StoredPath)

-- Beside the three tables every obligation rule keeps, two of this rule's
-- own: the modules whose calls the compiler is asked about, and the types it
-- says they call @runSettingsParser@ at.
share
  [mkPersist sqlSettings, mkMigrate "settingsDocsGoldenMigration"]
  [persistLowerCase|
SettingsDocsGoldenMade
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    span Span
    decl DeclName
    className Text
    typeHead TypeHead

SettingsDocsGoldenMet
    package PackageName
    kind ComponentKind
    typeHead TypeHead

SettingsDocsGoldenTemplateHaskell
    package PackageName
    moduleRef ModuleRef
    kind ComponentKind
    file StoredPath
    use TemplateHaskellUse

SettingsDocsGoldenCaller
    package PackageName
    file StoredPath

SettingsDocsGoldenCalledAt
    package PackageName
    typeHead TypeHead
|]
