{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands, over everything else.
--
-- @check@ and the split package-plus-project path share their layers but not
-- their plumbing: @check@ still round-trips facts through the codec in memory,
-- so the property that the two produce identical findings stays capable of
-- catching a fact that a project rule needs and extraction does not serialise.
module Hopinion.Run
  ( runCheck,
    runPackageCommand,
    runProjectCommand,
    runModuleCommand,
    factsForFile,
    factsForSource,
    runModuleLayer,
    runAnnotate,
    listRules,
    explainRule,
    buildPackage,
    runModulePhase,
    runPackagePhase,
    runProjectPhase,
    readPackageFrom,
    encodeFacts,
    decodeFacts,
    sourcesForReport,
    writeReportTo,
    readReportFrom,
  )
where

import Autodocodec (JSONCodec, parseJSONVia, parseJSONViaCodec, toJSONViaCodec)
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

-- | The whole project in one process, which is the development loop.
runCheck :: SourceRoot -> IO RunReport
runCheck root =
  withPackages root $ \models -> do
    built <- traverse (buildPackage root) models
    -- Through the codec and back, so that a rule reading what it never carried
    -- fails here rather than in CI.
    case traverse (roundTrip . fst) built of
      Left err -> pure (failedReport err)
      Right roundTripped ->
        pure
          ( mconcat (map snd built)
              <> projectReportFor (map packageFactsName roundTripped) roundTripped
          )

runPackageCommand :: SourceRoot -> Path Abs Dir -> Maybe FilePath -> IO RunReport
runPackageCommand root dir mOut = do
  eModels <- discoverPackages root dir
  case eModels of
    Left err -> pure (failedReport err)
    Right [] -> pure (failedReport (T.pack (unwords ["No cabal file under", toFilePath dir])))
    Right (pm : _) -> do
      (facts, report) <- buildPackage root pm
      case mOut of
        Nothing -> pure ()
        Just out -> do
          createDirectoryIfMissing True out
          LB.writeFile (out </> factsFile) (encodeFacts facts)
      pure report

-- | The project phase takes what the package phase produced, both halves of it:
-- the facts to make more findings out of, and the findings already made, which
-- it unions in rather than deriving again.
runProjectCommand :: [FilePath] -> [Text] -> IO RunReport
runProjectCommand packageDirs expectedNames = do
  results <- traverse readPackageFrom packageDirs
  case sequence results of
    Left err -> pure (failedReport err)
    Right pairs ->
      pure
        ( mconcat (map snd pairs)
            <> projectReportFor (map PackageName expectedNames) (map fst pairs)
        )

projectReportFor :: [PackageName] -> [PackageFacts] -> RunReport
projectReportFor expected factsList = case NE.nonEmpty (nub (sort expected)) of
  Nothing -> failedReport "The project layer was given no packages to expect."
  Just neExpected -> runProjectPhase neExpected factsList

-- | One module, for an editor or for debugging the parser. The context comes
-- from flags rather than from a cabal file, so this command never needs to
-- discover anything.
runModuleCommand :: Path Rel File -> [Text] -> ComponentKind -> IO RunReport
runModuleCommand file extensions component = runModuleLayer <$> factsForFile file extensions component

-- | One file's facts, with the file itself standing in for the module name.
-- Used by the module command and by the tests, so that neither reaches around
-- the extraction path the real run uses.
factsForFile :: Path Rel File -> [Text] -> ComponentKind -> IO ModuleContext
factsForFile file extensions component = do
  src <- readSource (toFilePath file)
  factsForSource (RelPath file) extensions component src

-- | The same, over source that is not on disk, which is what asking "would this
-- reformatted module attach its comments the same way" needs.
factsForSource :: RelPath -> [Text] -> ComponentKind -> Text -> IO ModuleContext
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
    Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
    Right parsed -> pure (extractModuleContext extractInput parsed)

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

-- | One package, read once: the module phase over every module in it, then the
-- package phase over what those modules carried.
--
-- Facts and findings come out together, because they are made together. The
-- module phase turns most of what it sees straight into findings, and what is
-- left is what some other rule asked to carry.
buildPackage :: SourceRoot -> PackageModel -> IO (PackageFacts, RunReport)
buildPackage root pm = do
  contexts <- concat <$> traverse (componentContexts root) (packageModelComponents pm)
  stray <- strayAnnotationsIn root pm
  let perModule = map runModulePhase contexts
  let facts =
        PackageFacts
          { packageFactsFormat = currentFormatVersion,
            packageFactsTool = currentToolVersion,
            packageFactsName = packageModelName pm,
            packageFactsRole = packageModelRole pm,
            packageFactsCabal = packageModelCabal pm,
            packageFactsExpectedModules =
              concatMap componentModelDeclaredModules (packageModelComponents pm),
            packageFactsModules = map fst perModule
          }
  let strayReport = complaintsReport mempty {complaintsProblems = stray}
  pure (facts, mconcat (map snd perModule) <> runPackagePhase facts <> strayReport)

componentContexts :: SourceRoot -> ComponentModel -> IO [ModuleContext]
componentContexts root cm = traverse (moduleContextFor root cm) (componentModelModules cm)

moduleContextFor :: SourceRoot -> ComponentModel -> ModuleModel -> IO ModuleContext
moduleContextFor _ cm mm = do
  let extractInput =
        ExtractInput
          { extractInputModule = moduleModelKey mm,
            extractInputRelPath = moduleModelRelPath mm,
            extractInputComponent = componentModelKind cm
          }
  case moduleModelSource mm of
    PreprocessedSource -> pure (preprocessedModuleContext extractInput)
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
        Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
        Right parsed -> pure (extractModuleContext extractInput parsed)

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

-- | A package's output is facts and findings side by side, because the phase
-- that made them made them together.
factsFile :: FilePath
factsFile = "facts.json"

readPackageFrom :: FilePath -> IO (Either Text (PackageFacts, RunReport))
readPackageFrom dir = do
  factsBytes <- LB.readFile (dir </> factsFile)
  case decodeFacts factsBytes of
    Left err -> pure (Left (T.pack (unwords [dir ++ ":", T.unpack err])))
    Right facts -> do
      report <- readReportFrom dir
      pure (fmap ((,) facts . fst) report)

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

-- | The module phase: what this module is to a rule that can see more than one
-- module, and what the rules that can only see this one already found.
--
-- Both at once, because they are made at once. Everything a module rule reads
-- has become a finding by the time this returns, so nothing of it is carried.
runModulePhase :: ModuleContext -> (ModuleFacts, RunReport)
runModulePhase ctx = (factsOf ctx, runModuleLayer ctx)

factsOf :: ModuleContext -> ModuleFacts
factsOf ctx =
  ModuleFacts
    { moduleFactsModule = moduleContextModule ctx,
      moduleFactsPath = moduleContextPath ctx,
      moduleFactsComponent = moduleContextComponent ctx,
      moduleFactsOutcome = moduleContextOutcome ctx,
      moduleFactsAnnotations = moduleContextAnnotations ctx,
      moduleFactsCarried =
        M.fromList [(ruleId r, v) | r <- allRules, Just v <- [carriedBy r ctx]]
    }

runModuleLayer :: ModuleContext -> RunReport
runModuleLayer mf =
  let report = layerReport LevelModule (resultFor (moduleContextOutcome mf)) (moduleContextAnnotations mf)
   in report
        { runReportComplaints =
            (runReportComplaints report) {complaintsProblems = moduleContextAnnotationProblems mf}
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

-- | The package phase: every package rule, over what the modules carried for it.
runPackagePhase :: PackageFacts -> RunReport
runPackagePhase pf =
  let (result, failures) = mconcat (map perRule (rulesAtLevel LevelPackage))
   in layerReport LevelPackage result (annotationsIn pf)
        <> mconcat (map failedReport failures)
  where
    perRule r = case ruleImpl r of
      PackageRule c ->
        case traverse (decodeCarried (packageCheckCodec c) (ruleId r) (packageFactsName pf)) (packageFactsModules pf) of
          Left err -> (noResult, [err])
          Right ms -> (packageCheckFindings c (packageViewOf pf ms), [])
      ModuleRule _ -> (noResult, [])
      ProjectRule _ -> (noResult, [])

-- | The project phase: every project rule, over what every module in every
-- package carried for it.
runProjectPhase :: NonEmpty PackageName -> [PackageFacts] -> RunReport
runProjectPhase expected factsList =
  case buildProjectIndex expected factsList of
    Left err -> failedReport err
    Right _ ->
      let (result, failures) = mconcat (map perRule (rulesAtLevel LevelProject))
       in layerReport LevelProject result (concatMap annotationsIn factsList)
            <> mconcat (map failedReport failures)
  where
    perRule r = case ruleImpl r of
      ProjectRule c ->
        case traverse (viewFor (projectCheckCodec c) (ruleId r)) factsList of
          Left err -> (noResult, [err])
          Right pvs ->
            ( projectCheckFindings
                c
                ProjectView {projectViewPackages = pvs, projectViewPairs = pairsOf factsList},
              []
            )
      ModuleRule _ -> (noResult, [])
      PackageRule _ -> (noResult, [])

    viewFor c rid pf =
      packageViewOf pf <$> traverse (decodeCarried c rid (packageFactsName pf)) (packageFactsModules pf)

-- | Which package tests which. A gen package is named after the package it
-- generates for, and that convention is the whole of this.
pairsOf :: [PackageFacts] -> [PackagePair]
pairsOf factsList =
  [ PackagePair
      { packagePairMain = packageFactsName pf,
        packagePairGen =
          let g = PackageName (T.concat [packageNameText (packageFactsName pf), "-gen"])
           in if g `elem` map packageFactsName factsList then GenPackage g else NoGenPackage
      }
  | pf <- factsList,
    packageFactsRole pf == RoleMain
  ]

packageViewOf :: PackageFacts -> [Carried a] -> PackageView a
packageViewOf pf ms =
  PackageView
    { packageViewName = packageFactsName pf,
      packageViewRole = packageFactsRole pf,
      packageViewCabal = packageFactsCabal pf,
      packageViewModules = ms
    }

-- | A module carrying nothing for a rule that asked to carry something is
-- absent input, and absent input is an error.
decodeCarried :: JSONCodec a -> RuleId -> PackageName -> ModuleFacts -> Either Text (Carried a)
decodeCarried c rid pkg mf =
  case M.lookup rid (moduleFactsCarried mf) of
    Nothing ->
      Left
        ( T.pack
            ( unwords
                [ "Package",
                  T.unpack (packageNameText pkg),
                  "carries nothing for",
                  T.unpack (ruleIdText rid),
                  "in module",
                  T.unpack (moduleKeyText (moduleFactsModule mf))
                ]
            )
        )
    Just value -> case JSON.parseEither (parseJSONVia c) value of
      Left err ->
        Left (T.pack (unwords [T.unpack (ruleIdText rid), "cannot read what it carried:", err]))
      Right facts ->
        Right
          Carried
            { carriedModule = moduleFactsModule mf,
              carriedPath = moduleFactsPath mf,
              carriedComponent = moduleFactsComponent mf,
              carriedFacts = facts
            }

annotationsIn :: PackageFacts -> [AnnotationFact]
annotationsIn = concatMap moduleFactsAnnotations . packageFactsModules

moduleChecks :: [ModuleContext -> CheckResult]
moduleChecks = [moduleCheckFindings c | r <- rulesAtLevel LevelModule, ModuleRule c <- [ruleImpl r]]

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
