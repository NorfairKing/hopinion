-- | The rules this tool ships with. Adding one is a line here and nothing else.
--
-- A list rather than a set, because building a set can fail and this list can
-- only fail it on something a test asserts rather than something a run could
-- hit, so a value carrying that failure would hand every caller a branch it
-- cannot act on.
module Hopinion.Rule.Registry (hopinion, builtinRules) where

import Hopinion (hopinionWith)
import qualified Hopinion.Check.Comment.BareTodo.Rule as BareTodo
import qualified Hopinion.Check.Comment.CouplingConnection.Rule as CouplingConnection
import qualified Hopinion.Check.Hs.FileExistenceToctou.Rule as FileExistenceToctou
import qualified Hopinion.Check.Hs.JsonViaAutodocodec.Rule as JsonViaAutodocodec
import qualified Hopinion.Check.Hs.LambdaCase.Rule as LambdaCase
import qualified Hopinion.Check.Hs.NewtypeNotSynonym.Rule as NewtypeNotSynonym
import qualified Hopinion.Check.Hs.NoCustomEq.Rule as NoCustomEq
import qualified Hopinion.Check.Hs.NoCustomOrd.Rule as NoCustomOrd
import qualified Hopinion.Check.Hs.NoCustomShowRead.Rule as NoCustomShowRead
import qualified Hopinion.Check.Hs.NoFilePath.Rule as NoFilePath
import qualified Hopinion.Check.Hs.NoSemigroupOnText.Rule as NoSemigroupOnText
import qualified Hopinion.Check.Hs.NoStringError.Rule as NoStringError
import qualified Hopinion.Check.Hs.OneLetPerBinding.Rule as OneLetPerBinding
import qualified Hopinion.Check.Hs.OptEnvConfOnly.Rule as OptEnvConfOnly
import qualified Hopinion.Check.Hs.PrefixNaming.Rule as PrefixNaming
import qualified Hopinion.Check.Hs.RecordFieldPerLine.Rule as RecordFieldPerLine
import qualified Hopinion.Check.Hs.ShowTypeApplication.Rule as ShowTypeApplication
import qualified Hopinion.Check.Hs.StrictFields.Rule as StrictFields
import qualified Hopinion.Check.Hs.TestOneSpecPerFile.Rule as TestOneSpecPerFile
import qualified Hopinion.Check.Hs.UndefinedOnlyForTrick.Rule as UndefinedOnlyForTrick
import qualified Hopinion.Check.Package.AppOnlyMain.Rule as AppOnlyMain
import qualified Hopinion.Check.Package.GenValidInGenPackage.Rule as GenValidInGenPackage
import qualified Hopinion.Check.Package.NoByteStringLiteral.Rule as NoByteStringLiteral
import qualified Hopinion.Check.Package.NoNarrowingConversion.Rule as NoNarrowingConversion
import qualified Hopinion.Check.Package.NoPartialDivision.Rule as NoPartialDivision
import qualified Hopinion.Check.Package.NoPartialListFunctions.Rule as NoPartialListFunctions
import qualified Hopinion.Check.Package.NoRestatedGenValidDefaults.Rule as NoRestatedGenValidDefaults
import qualified Hopinion.Check.Package.StrictAccumulator.Rule as StrictAccumulator
import qualified Hopinion.Check.Package.ValidateExtendsGeneric.Rule as ValidateExtendsGeneric
import qualified Hopinion.Check.Project.EqSpecPerWrittenOutEq.Rule as EqSpecPerWrittenOutEq
import qualified Hopinion.Check.Project.GenValidSpecPerGenValid.Rule as GenValidSpecPerGenValid
import qualified Hopinion.Check.Project.GenValidWithoutExtraChecking.Rule as GenValidWithoutExtraChecking
import qualified Hopinion.Check.Project.HashableSpecPerWrittenOutHashable.Rule as HashableSpecPerWrittenOutHashable
import qualified Hopinion.Check.Project.JsonSpecPerJsonType.Rule as JsonSpecPerJsonType
import qualified Hopinion.Check.Project.MonoidSpecPerWrittenOutMonoid.Rule as MonoidSpecPerWrittenOutMonoid
import qualified Hopinion.Check.Project.NoCatchAllOwnSum.Rule as NoCatchAllOwnSum
import qualified Hopinion.Check.Project.OrdSpecPerWrittenOutOrd.Rule as OrdSpecPerWrittenOutOrd
import qualified Hopinion.Check.Project.PersistSpecPerPersistField.Rule as PersistSpecPerPersistField
import qualified Hopinion.Check.Project.SettingsDocsGoldenPerHasParser.Rule as SettingsDocsGoldenPerHasParser
import qualified Hopinion.Check.Project.SettingsLintSpecPerHasParser.Rule as SettingsLintSpecPerHasParser
import qualified Hopinion.Check.Project.SydtestOnly.Rule as SydtestOnly
import qualified Hopinion.Check.Repository.UseHlint.Rule as UseHlint
import qualified Hopinion.Check.Test.NoTestHelpers.Rule as NoTestHelpers
import Hopinion.Rule (Rule)

-- | hopinion with the rules it ships with, which is what its executable runs.
hopinion :: IO ()
hopinion = hopinionWith builtinRules

builtinRules :: [Rule]
builtinRules =
  [ AppOnlyMain.rule,
    BareTodo.rule,
    CouplingConnection.rule,
    EqSpecPerWrittenOutEq.rule,
    FileExistenceToctou.rule,
    GenValidInGenPackage.rule,
    GenValidSpecPerGenValid.rule,
    GenValidWithoutExtraChecking.rule,
    HashableSpecPerWrittenOutHashable.rule,
    JsonSpecPerJsonType.rule,
    JsonViaAutodocodec.rule,
    LambdaCase.rule,
    MonoidSpecPerWrittenOutMonoid.rule,
    NewtypeNotSynonym.rule,
    NoByteStringLiteral.rule,
    NoCatchAllOwnSum.rule,
    NoCustomEq.rule,
    NoCustomOrd.rule,
    NoCustomShowRead.rule,
    NoFilePath.rule,
    NoNarrowingConversion.rule,
    NoPartialDivision.rule,
    NoPartialListFunctions.rule,
    NoRestatedGenValidDefaults.rule,
    NoSemigroupOnText.rule,
    NoStringError.rule,
    NoTestHelpers.rule,
    OneLetPerBinding.rule,
    OptEnvConfOnly.rule,
    OrdSpecPerWrittenOutOrd.rule,
    PersistSpecPerPersistField.rule,
    PrefixNaming.rule,
    RecordFieldPerLine.rule,
    SettingsDocsGoldenPerHasParser.rule,
    SettingsLintSpecPerHasParser.rule,
    ShowTypeApplication.rule,
    StrictAccumulator.rule,
    StrictFields.rule,
    SydtestOnly.rule,
    TestOneSpecPerFile.rule,
    UndefinedOnlyForTrick.rule,
    UseHlint.rule,
    ValidateExtendsGeneric.rule
  ]
