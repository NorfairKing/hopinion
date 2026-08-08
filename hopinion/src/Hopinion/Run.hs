{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands, over everything else.
--
-- @check@ and the split package-plus-project path share their layers but not
-- their plumbing: @check@ still round-trips facts through the codec in memory,
-- so the property that the two produce identical findings stays capable of
-- catching a fact that a project rule needs and extraction does not serialise.
module Hopinion.Run
  ( FactsOnly (..),
    runCheck,
    runPackageCommand,
    runProjectCommand,
    runModuleCommand,
    factsForFile,
    factsForSource,
    runModuleLayer,
    runAnnotate,
    listRules,
    explainRule,
    buildPackageFacts,
    runPackageLayer,
    runProjectLayer,
    encodeFacts,
    decodeFacts,
    sourcesForReport,
    writeReportTo,
    readReportFrom,
  )
where

import Autodocodec (parseJSONViaCodec, toJSONViaCodec)
import Control.Monad (filterM)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LB
import Data.Either (lefts, rights)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Hopinion.Annotation
import Hopinion.Extract
import Hopinion.Facts
import Hopinion.Index
import Hopinion.Parse
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry
import Path (Abs, Dir, File, Path, Rel, toFilePath)
import Path.IO (doesFileExist)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

-- | Whether this run exists to produce facts for a later layer. The project
-- layer needs a package's facts even when that package's own checks are red,
-- so the two are separate derivations and this is what separates them.
data FactsOnly
  = AlsoCheck
  | FactsOnly
  deriving (Show, Eq)

-- | The whole project in one process, which is the development loop.
runCheck :: SourceRoot -> IO RunReport
runCheck root =
  withPackages root $ \models -> do
    factsList <- traverse (buildPackageFacts root) models
    -- Through the codec and back, so that a project rule reading a fact
    -- extraction does not serialise fails here rather than in CI.
    case traverse roundTrip factsList of
      Left err -> pure (failedReport err)
      Right roundTripped -> do
        let packageReports = map runPackageLayer roundTripped
        let expected = map packageFactsName roundTripped
        pure (mconcat packageReports <> projectReportFor expected roundTripped)

runPackageCommand :: SourceRoot -> Path Abs Dir -> Maybe FilePath -> FactsOnly -> IO RunReport
runPackageCommand root dir mFactsOut factsOnly = do
  eModels <- discoverPackages root dir
  case eModels of
    Left err -> pure (failedReport err)
    Right [] -> pure (failedReport (T.pack (unwords ["No cabal file under", toFilePath dir])))
    Right (pm : _) -> do
      facts <- buildPackageFacts root pm
      case mFactsOut of
        Nothing -> pure ()
        Just out -> LB.writeFile out (encodeFacts facts)
      pure $ case factsOnly of
        FactsOnly -> emptyReport
        AlsoCheck -> runPackageLayer facts

runProjectCommand :: [FilePath] -> [Text] -> IO RunReport
runProjectCommand factFiles expectedNames = do
  contents <- traverse LB.readFile factFiles
  case traverse decodeFacts contents of
    Left err -> pure (failedReport err)
    Right factsList ->
      pure (projectReportFor (map PackageName expectedNames) factsList)

projectReportFor :: [PackageName] -> [PackageFacts] -> RunReport
projectReportFor expected factsList = case NE.nonEmpty (nub (sort expected)) of
  Nothing -> failedReport "The project layer was given no packages to expect."
  Just neExpected -> runProjectLayer neExpected factsList

-- | One module, for an editor or for debugging the parser. The context comes
-- from flags rather than from a cabal file, so this command never needs to
-- discover anything.
runModuleCommand :: Path Rel File -> [Text] -> ComponentKind -> IO RunReport
runModuleCommand file extensions component = runModuleLayer <$> factsForFile file extensions component

-- | One file's facts, with the file itself standing in for the module name.
-- Used by the module command and by the tests, so that neither reaches around
-- the extraction path the real run uses.
factsForFile :: Path Rel File -> [Text] -> ComponentKind -> IO ModuleFacts
factsForFile file extensions component = do
  src <- readSource (toFilePath file)
  factsForSource (RelPath file) extensions component src

-- | The same, over source that is not on disk, which is what asking "would this
-- reformatted module attach its comments the same way" needs.
factsForSource :: RelPath -> [Text] -> ComponentKind -> Text -> IO ModuleFacts
factsForSource rp extensions component src = do
  let file = T.unpack (relPathText rp)
  let input =
        ParseInput
          { parseInputFile = file,
            parseInputRelPath = rp,
            parseInputDefaultExtensions = extensions,
            parseInputSource = T.unpack src
          }
  let extractInput =
        ExtractInput
          { extractInputModule = ModuleKey (relPathText rp),
            extractInputRelPath = rp,
            extractInputComponent = component
          }
  parseHaskellModule input >>= \case
    Left (errLoc, msg) -> pure (failedModuleFacts extractInput errLoc msg)
    Right parsed -> pure (extractModuleFacts extractInput parsed)

-- | Adoption: a suppression for every current finding, with a reason that is
-- truthful, greppable and countable, so the debt is a number that can only be
-- paid down.
runAnnotate :: SourceRoot -> IO (RunReport, Int)
runAnnotate root = do
  report <- runCheck root
  let findings = complaintsFindings (runReportComplaints report)
  let files = nub (map (spanFile . findingSpan) findings)
  inserted <- traverse (annotateFile root findings) files
  pure (report, sum inserted)

-- | Rewriting happens on the file's bytes, not on decoded text.
--
-- Reading is deliberately lenient, because a byte sequence this tool cannot
-- decode is not the same problem as a module that does not parse. Writing the
-- decoded text back would turn that leniency into data loss: every byte the
-- decoder replaced would be replaced on disk too. Lines are bytes between
-- newlines whatever the encoding, so splitting there and splicing in the new
-- lines leaves every existing byte exactly as it was, trailing newline
-- included.
annotateFile :: SourceRoot -> [Finding] -> RelPath -> IO Int
annotateFile root findings relFile =
  -- annotate is a development command run at a repository root, so every
  -- reported path is one this root can resolve.
  case sourceFileIn root relFile of
    Nothing -> pure 0
    Just path -> do
      let mine = [f | f <- findings, spanFile (findingSpan f) == relFile]
      raw <- BS.readFile (toFilePath path)
      let byteLines = splitOnNewline raw
      let plan = annotationPlan mine (map (TE.decodeUtf8With TE.lenientDecode) byteLines)
      let annotated = insertAt (M.map (map TE.encodeUtf8) plan) byteLines
      BS.writeFile (toFilePath path) (spliceLines raw annotated)
      pure (length annotated - length byteLines)

-- | The file's lines, as bytes. A trailing newline leaves no empty line after
-- it, so that rejoining is the identity when nothing was inserted.
splitOnNewline :: BS.ByteString -> [BS.ByteString]
splitOnNewline bs
  | BS.null bs = []
  | otherwise =
      let pieces = BS8.split '\n' bs
       in if BS.isSuffixOf (BS8.pack "\n") bs then init' pieces else pieces
  where
    init' xs = take (length xs - 1) xs

-- | Rejoin, keeping the original file's answer to whether it ends in a newline.
spliceLines :: BS.ByteString -> [BS.ByteString] -> BS.ByteString
spliceLines original ls =
  let joined = BS8.intercalate (BS8.pack "\n") ls
   in if BS.null original || BS.isSuffixOf (BS8.pack "\n") original
        then BS.append joined (BS8.pack "\n")
        else joined

listRules :: Text
listRules =
  T.unlines
    [ T.intercalate
        "\t"
        [ ruleIdText (ruleId r),
          levelText (ruleLevel r),
          classText (ruleClass r),
          guideRefFile (ruleGuide r)
        ]
    | r <- allRules
    ]

explainRule :: RuleId -> Text
explainRule rid =
  let r = ruleFor rid
   in T.unlines
        [ ruleIdText (ruleId r),
          ruleText r,
          T.concat
            [ "From ",
              guideRefFile (ruleGuide r),
              ": ",
              guideRefSection (ruleGuide r)
            ],
          T.concat ["Level: ", levelText (ruleLevel r), ", class: ", classText (ruleClass r)]
        ]

withPackages :: SourceRoot -> ([PackageModel] -> IO RunReport) -> IO RunReport
withPackages root act = do
  eModels <- discoverPackages root (sourceRootDir root)
  case eModels of
    Left err -> pure (failedReport err)
    Right models -> act models

buildPackageFacts :: SourceRoot -> PackageModel -> IO PackageFacts
buildPackageFacts root pm = do
  moduleFactsList <- concat <$> traverse (componentFacts root) (packageModelComponents pm)
  stray <- strayAnnotationsIn root pm
  pure
    PackageFacts
      { packageFactsFormat = currentFormatVersion,
        packageFactsTool = currentToolVersion,
        packageFactsName = packageModelName pm,
        packageFactsRole = packageModelRole pm,
        packageFactsCabal = packageModelCabal pm,
        packageFactsExpectedModules =
          concatMap componentModelDeclaredModules (packageModelComponents pm),
        packageFactsModules = moduleFactsList,
        packageFactsStrayAnnotations = stray
      }

componentFacts :: SourceRoot -> ComponentModel -> IO [ModuleFacts]
componentFacts root cm = traverse (moduleFactsFor root cm) (componentModelModules cm)

moduleFactsFor :: SourceRoot -> ComponentModel -> ModuleModel -> IO ModuleFacts
moduleFactsFor _ cm mm = do
  let extractInput =
        ExtractInput
          { extractInputModule = moduleModelKey mm,
            extractInputRelPath = moduleModelRelPath mm,
            extractInputComponent = componentModelKind cm
          }
  case moduleModelSource mm of
    PreprocessedSource -> pure (preprocessedModuleFacts extractInput)
    HaskellSource -> do
      src <- readSource (toFilePath (moduleModelFile mm))
      let input =
            ParseInput
              { parseInputFile = toFilePath (moduleModelFile mm),
                parseInputRelPath = moduleModelRelPath mm,
                parseInputDefaultExtensions = componentModelDefaultExtensions cm,
                parseInputSource = T.unpack src
              }
      parseHaskellModule input >>= \case
        Left (errLoc, msg) -> pure (failedModuleFacts extractInput errLoc msg)
        Right parsed -> pure (extractModuleFacts extractInput parsed)

-- | Lenient decoding, because a byte sequence this tool cannot decode is not
-- the same problem as a module that does not parse, and conflating them would
-- make the parse-failure signal useless.
readSource :: FilePath -> IO Text
readSource f = TE.decodeUtf8With TE.lenientDecode <$> BS.readFile f

-- | A report as an artifact: the data for a later command to judge, and the
-- rendering for a person to read.
--
-- The rendering is written here rather than by whatever judges it, because
-- rendering needs the source and this is the layer that has it.
-- | Encoded here rather than through a text handle, because a report is drawn
-- with box-drawing characters and a Nix build runs under the C locale, where
-- writing one through the locale encoding fails outright.
writeReportTo :: FilePath -> SourceMap -> RunReport -> IO ()
writeReportTo dir sources report = do
  createDirectoryIfMissing True dir
  LB.writeFile (dir </> reportDataFile) (encodeReport report)
  BS.writeFile (dir </> reportTextFile) (TE.encodeUtf8 (renderReport sources report))

readReportFrom :: FilePath -> IO (Either Text (RunReport, Text))
readReportFrom dir = do
  contents <- LB.readFile (dir </> reportDataFile)
  case decodeReport contents of
    Left err -> pure (Left (T.pack (unwords [dir ++ ":", T.unpack err])))
    Right report -> do
      rendered <- TE.decodeUtf8 <$> BS.readFile (dir </> reportTextFile)
      pure (Right (report, rendered))

reportDataFile :: FilePath
reportDataFile = "report.json"

reportTextFile :: FilePath
reportTextFile = "report.txt"

-- | The source of every file the report points into, so that findings can be
-- shown against the code rather than only located, and a complaint for every
-- file the roots given do not account for.
--
-- One root per package, because the project layer runs on fact files whose
-- paths are repository-relative while the sources it is given are per-package
-- subtrees. Getting that mapping wrong used to mean a report with nothing under
-- it and nobody the wiser, which is the same silent degradation the fact-file
-- check exists to prevent, one flag over. So it is a complaint, and the report
-- carries it.
sourcesForReport :: [SourceRoot] -> RunReport -> IO (SourceMap, Complaints)
sourcesForReport roots report = do
  found <- traverse readOne (reportFiles report)
  pure
    ( SourceMap (M.fromList (rights found)),
      mempty {complaintsFailures = lefts found}
    )
  where
    readOne rp = do
      existing <- filterM doesFileExist (mapMaybe (`sourceFileIn` rp) roots)
      case existing of
        [] ->
          pure
            ( Left
                ( T.pack
                    ( unwords
                        [ "No source for",
                          T.unpack (relPathText rp) ++ ",",
                          "so it cannot be shown against its code.",
                          "Pass --source PREFIX=DIR for the package it is in."
                        ]
                    )
                )
            )
        (path : _) -> Right . (,) rp <$> readSource (toFilePath path)

-- | One level's verdict: what its rules found, with its own suppressions given
-- the chance to answer for it.
--
-- The three layers differ only in what they run over and where their
-- suppressions live, so the report is built once here.
layerReport :: Level -> CheckResult -> [AnnotationFact] -> RunReport
layerReport level result inScope =
  let annotations = annotationsAtLevel level inScope
      sup = applySuppression annotations (checkResultFindings result)
   in RunReport
        { runReportComplaints =
            mempty
              { complaintsFindings = suppressionRemaining sup,
                complaintsUnused = suppressionUnused sup,
                complaintsOverBroad = suppressionOverBroad sup
              },
          runReportStats =
            RunStats
              { runStatsAbstentions = checkResultAbstentions result,
                runStatsAnnotations = annotations,
                runStatsRulesRun = S.fromList (map ruleId (rulesAtLevel level))
              }
        }

runModuleLayer :: ModuleFacts -> RunReport
runModuleLayer mf =
  let report = layerReport LevelModule (resultFor (moduleFactsOutcome mf)) (moduleFactsAnnotations mf)
   in report
        { runReportComplaints =
            (runReportComplaints report) {complaintsProblems = moduleFactsAnnotationProblems mf}
        }
  where
    resultFor = \case
      ParsedOk -> foldMap ($ mf) moduleChecks
      -- A module that did not parse is the project layer's error to report,
      -- and running rules over its empty facts would find nothing and mean
      -- nothing.
      ParseFailed _ _ -> abstainAll AbstainedUnparsedModule
      -- Compliance and "nothing to read" look identical in a finding count, so
      -- a module nobody can read says so once per rule.
      NotHaskellSource -> abstainAll AbstainedPreprocessedModule
    abstainAll reason =
      CheckResult
        { checkResultFindings = [],
          checkResultAbstentions =
            [ Abstention
                { abstentionRule = ruleId r,
                  abstentionSpan = moduleSpan mf,
                  abstentionReason = reason
                }
            | r <- rulesAtLevel LevelModule
            ]
        }

runPackageLayer :: PackageFacts -> RunReport
runPackageLayer pf =
  let report = layerReport LevelPackage (foldMap ($ pf) packageChecks) (annotationsIn pf)
   in foldMap runModuleLayer (packageFactsModules pf)
        <> report
          { runReportComplaints =
              (runReportComplaints report) {complaintsProblems = packageFactsStrayAnnotations pf}
          }

annotationsIn :: PackageFacts -> [AnnotationFact]
annotationsIn = concatMap moduleFactsAnnotations . packageFactsModules

moduleChecks :: [ModuleFacts -> CheckResult]
moduleChecks = [impl | r <- rulesAtLevel LevelModule, ImplModule impl <- [ruleImpl r]]

packageChecks :: [PackageFacts -> CheckResult]
packageChecks = [impl | r <- rulesAtLevel LevelPackage, ImplPackage impl <- [ruleImpl r]]

projectChecks :: [ProjectIndex -> CheckResult]
projectChecks = [impl | r <- rulesAtLevel LevelProject, ImplProject impl <- [ruleImpl r]]

runProjectLayer :: NonEmpty PackageName -> [PackageFacts] -> RunReport
runProjectLayer expected factsList =
  case buildProjectIndex expected factsList of
    Left err -> failedReport err
    Right index ->
      layerReport
        LevelProject
        (foldMap ($ index) projectChecks)
        (concatMap annotationsIn factsList)

-- | Each level judges exactly the annotations naming its own rules, which is
-- what keeps unused-annotation detection sound without a global pass.
annotationsAtLevel :: Level -> [AnnotationFact] -> [AnnotationFact]
annotationsAtLevel l = filter ((== l) . ruleLevel . ruleFor . annotationFactRule)

encodeFacts :: PackageFacts -> LB.ByteString
encodeFacts = JSON.encode . toJSONViaCodec

decodeFacts :: LB.ByteString -> Either Text PackageFacts
decodeFacts bs = case JSON.eitherDecode bs of
  Left err -> Left (T.pack err)
  Right value -> case JSON.parseEither parseJSONViaCodec value of
    Left err -> Left (T.pack err)
    Right facts -> Right facts

roundTrip :: PackageFacts -> Either Text PackageFacts
roundTrip = decodeFacts . encodeFacts

-- | A suppression in a file no component claims is watched by nobody, so it is
-- reported as something the tool could not judge rather than left to rot.
strayAnnotationsIn :: SourceRoot -> PackageModel -> IO [AnnotationProblem]
strayAnnotationsIn root pm = do
  files <- unclaimedSourceFiles pm
  concat <$> traverse problemIn [(rp, f) | f <- files, Just rp <- [relPathIn root f]]
  where
    problemIn (rp, file) = do
      contents <- readSource (toFilePath file)
      pure
        [ AnnotationProblem
            { annotationProblemSpan = wholeFileSpan rp,
              annotationProblemMessage =
                "This file is in no cabal component, so no suppression in it is ever judged. \
                \Add the module to its component, or delete the file."
            }
        | T.isInfixOf "[allow:" contents
        ]
