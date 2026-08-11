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
    HieDirectories (..),
    noHieDirectories,
    runPackageCommand,
    runProjectCommand,
    runModuleCommand,
    factsForFile,
    factsForSource,
    runModuleLayer,
    runAnnotate,
    listRules,
    explainRule,
    storeMigrations,
    writePackage,
    runPackagePhase,
    runProjectPhase,
  )
where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (traverse_)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist.Sql (Migration)
import Hopinion.Annotation
import Hopinion.Compiled
import Hopinion.Extract
import Hopinion.Facts
import Hopinion.Parse
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Rule.Registry
import Hopinion.Store
import Path (Abs, Dir, File, Path, Rel, toFilePath)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

-- | Every table the envelope and the rules between them need.
storeMigrations :: [Migration]
storeMigrations = ruleMigrations allRules

-- | The whole project in one process, which is the development loop.
--
-- One store with nowhere to put it, so the phases run over exactly the code the
-- layered path runs over, and the two can be asserted to agree.
runCheck :: HieDirectories -> SourceRoot -> IO RunReport
runCheck hieDirs root =
  withPackages root $ \models ->
    withMemoryStore storeMigrations $ do
      writeMeta
      written <- traverse (writePackage hieDirs root) models
      -- One value per module, handed to each phase at that phase's own scope, so
      -- a module some rule asks about is read once for all three of them and a
      -- module nothing asks about is never read at all.
      let byPackage = M.fromList (zip (map packageModelName models) (map snd written))
      names <- packageNames
      packageReports <- traverse (\n -> runPackagePhase n (M.findWithDefault mempty n byPackage)) names
      projectReport <- projectReportFor names (mconcat (map snd written))
      pure (mconcat (map fst written) <> mconcat packageReports <> projectReport)

runPackageCommand :: HieDirectories -> SourceRoot -> Path Abs Dir -> Maybe FilePath -> IO RunReport
runPackageCommand hieDirs root dir mOut = do
  eModels <- discoverPackages root dir
  case eModels of
    Left err -> pure (failedReport err)
    Right [] -> pure (failedReport (T.pack (unwords ["No cabal file under", toFilePath dir])))
    Right (pm : _) -> do
      traverse_ (createDirectoryIfMissing True) mOut
      withStore storeMigrations (maybe ":memory:" (</> factsFile) mOut) $ do
        writeMeta
        (moduleReport, compiled) <- writePackage hieDirs root pm
        packageReport <- runPackagePhase (packageModelName pm) compiled
        pure (moduleReport <> packageReport)

-- | The project phase takes what the package phase produced, both halves of it:
-- the store to make more findings out of, and the findings already made, which
-- it unions in rather than deriving again.
runProjectCommand :: HieDirectories -> [FilePath] -> [Text] -> Maybe FilePath -> IO RunReport
runProjectCommand hieDirs packageDirs expectedNames mOut = do
  earlier <- traverse readReportFrom packageDirs
  case sequence earlier of
    Left err -> pure (failedReport err)
    Right reports -> do
      traverse_ (createDirectoryIfMissing True) mOut
      withStore storeMigrations (maybe ":memory:" (</> factsFile) mOut) $ do
        writeMeta
        mapM_ (mergeStore . (</> factsFile)) packageDirs
        -- This process never saw the source, so the modules to look up come
        -- from the merged facts. That is also what keeps this path and the
        -- one-process path asking about the same set.
        modules <- storedModules
        -- Only the modules that were read as Haskell, because a build is held to
        -- covering what this tool read and it read nothing of the others.
        compiled <-
          liftIO
            ( compiledModulesFor
                hieDirs
                [ (moduleRefModule (storedModuleModuleRef m), storedModulePath m)
                | m <- modules,
                  ParsedOk <- [storedModuleOutcome m]
                ]
            )
        projectReport <- projectReportFor (map PackageName expectedNames) compiled
        pure (mconcat (map fst reports) <> projectReport)

projectReportFor :: [PackageName] -> CompiledModules -> Query RunReport
projectReportFor expected compiled = case NE.nonEmpty (nub (sort expected)) of
  Nothing -> pure (failedReport "The project layer was given no packages to expect.")
  Just neExpected -> runProjectPhase neExpected compiled

-- | One module, for an editor or for debugging the parser. The context comes
-- from flags rather than from a cabal file, so this command never needs to
-- discover anything.
runModuleCommand :: Path Rel File -> [Text] -> ComponentKind -> IO RunReport
runModuleCommand file extensions component = runModuleLayer Nothing <$> factsForFile file extensions component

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
            parseInputSource = src
          }
  let extractInput =
        ExtractInput
          { extractInputModule = ModuleKey (relPathText rp),
            extractInputRelPath = rp,
            extractInputComponent = component,
            -- The module command is given a file rather than a package, so
            -- there is no cabal file to say which component claims it.
            extractInputComponentName = ComponentName "lib"
          }
  parseHaskellModule input >>= \case
    Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
    Right parsed -> pure (extractModuleContext extractInput parsed)

-- | Adoption: a suppression for every current finding, with a reason that is
-- truthful, greppable and countable, so the debt is a number that can only be
-- paid down.
runAnnotate :: HieDirectories -> SourceRoot -> IO (RunReport, Int)
runAnnotate hieDirs root = do
  report <- runCheck hieDirs root
  let findings = complaintsFindings (runReportComplaints report)
  let files = nub (map (spanFile . findingSpan) findings)
  inserted <- traverse (annotateFile root findings) files
  pure (report, sum inserted)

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

-- | One package, read once: the module phase over every module in it, writing
-- what the later phases need into the store and returning what the module rules
-- already found.
--
-- What a build said about this package's modules comes back with it, because
-- each module read its own on the way past and the package phase is about to
-- want all of them.
writePackage :: HieDirectories -> SourceRoot -> PackageModel -> Query (RunReport, CompiledModules)
writePackage hieDirs root pm = do
  contexts <- liftIO (readModules root (packageModelComponents pm))
  -- One deferred read per module, shared by all three scopes, so a module some
  -- rule asks about is read once for the lot of them and a module nothing asks
  -- about is never opened.
  --
  -- Only the modules that were read as Haskell, because a build is held to
  -- covering what this tool read and it read nothing of the others.
  compiled <-
    liftIO
      ( compiledModulesFor
          hieDirs
          [ (moduleContextModule ctx, moduleContextPath ctx)
          | ctx <- contexts,
            ParsedOk <- [moduleContextOutcome ctx]
          ]
      )
  stray <- liftIO (strayAnnotationsIn root pm)
  writePackageEnvelope
    pkg
    (packageModelRole pm)
    (packageModelCabal pm)
    [ ModuleRef {moduleRefComponent = componentModelName c, moduleRefModule = m}
    | c <- packageModelComponents pm,
      m <- componentModelDeclaredModules c
    ]
  mapM_ writeContext contexts
  moduleReports <-
    liftIO (traverse (\ctx -> flip runModuleLayer ctx <$> compiledForModuleLayer compiled ctx) contexts)
  pure
    ( mconcat moduleReports <> complaintsReport mempty {complaintsProblems = stray},
      compiled
    )
  where
    pkg = packageModelName pm

    writeContext ctx = do
      writeModuleEnvelope
        pkg
        (moduleContextRef ctx)
        (moduleContextPath ctx)
        (moduleContextOutcome ctx)
        (moduleContextAnnotations ctx)
      mapM_ (\r -> carryOf r pkg ctx) allRules

-- | Every module of every component, read in parallel.
--
-- Reading a module is the whole cost of a run and modules do not depend on each
-- other, so this is the one place worth spending cores on. The store is not
-- touched here: what comes back is written afterwards, in one thread, in the
-- order the modules were declared in.
--
-- In as many chunks as there are capabilities rather than one thread per
-- module, because a thread per module means a parse per module in flight and
-- the residency of a run becomes the residency of a repository. Contiguous
-- chunks, so that concatenating them is the order they were in.
readModules :: SourceRoot -> [ComponentModel] -> IO [ModuleContext]
readModules root components = do
  capabilities <- getNumCapabilities
  let work = [(cm, mm) | cm <- components, mm <- componentModelModules cm]
  concat <$> mapConcurrently (traverse (uncurry (moduleContextFor root))) (chunksOf capabilities work)

-- | Into at most @n@ contiguous pieces, as evenly as the length allows.
chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs
  | n <= 1 = [xs]
  | otherwise =
      let size = max 1 ((length xs + n - 1) `div` n)
          go [] = []
          go ys = let (here, rest) = splitAt size ys in here : go rest
       in go xs

moduleContextFor :: SourceRoot -> ComponentModel -> ModuleModel -> IO ModuleContext
moduleContextFor _ cm mm = do
  let extractInput =
        ExtractInput
          { extractInputModule = moduleModelKey mm,
            extractInputRelPath = moduleModelRelPath mm,
            extractInputComponent = componentModelKind cm,
            extractInputComponentName = componentModelName cm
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
                parseInputSource = src
              }
      parseHaskellModule input >>= \case
        Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
        Right parsed -> pure (extractModuleContext extractInput parsed)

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
              { runStatsUnread = [],
                runStatsCompiled = 0,
                runStatsAnnotations = annotations,
                runStatsRulesRun = S.fromList (map ruleId (rulesAtLevel level))
              }
        }

-- | The module phase: what this module is to a rule that can see more than one
-- module, and what the rules that can only see this one already found.
--
-- Both at once, because they are made at once. Everything a module rule reads
-- has become a finding by the time this returns, so nothing of it is carried.
-- | The module phase for one module, over what the parser saw and, for the
-- rules that take it, over what the compiler wrote down.
--
-- Reading is the caller's job, because whether to read is:
-- 'moduleLayerNeedsCompiler' says whether any module rule can look at one at
-- all.
--
-- A module the rules cannot run over is not a module they know nothing about,
-- because those are two different things and only one of them is this tool's
-- to report. A module that did not parse is a failure of the run, said with
-- the position and the message the parser gave. A module whose source is a
-- preprocessor's input holds no Haskell, so the Haskell rules have nothing to
-- say about it and say nothing; 'runStatsUnread' is what keeps that from
-- reading as compliance.
runModuleLayer :: Maybe CompiledModule -> ModuleContext -> RunReport
runModuleLayer compiled mf =
  let report = layerReport LevelModule (resultFor (moduleContextOutcome mf)) (moduleContextAnnotations mf)
   in report
        { runReportComplaints =
            (runReportComplaints report)
              { complaintsProblems = moduleContextAnnotationProblems mf,
                complaintsFailures = failures (moduleContextOutcome mf)
              },
          runReportStats = (runReportStats report) {runStatsUnread = unread (moduleContextOutcome mf)}
        }
  where
    resultFor = \case
      ParsedOk -> foldMap (\c -> c compiled mf) moduleChecks
      ParseFailed _ _ -> noResult
      NotHaskellSource -> noResult

    failures = \case
      ParsedOk -> []
      NotHaskellSource -> []
      ParseFailed errLoc msg ->
        [ T.pack
            ( unwords
                [ T.unpack (relPathText (moduleContextPath mf)) ++ ":" ++ show (positionLine errLoc) ++ ":" ++ show (positionCol errLoc) ++ ":",
                  T.unpack msg
                ]
            )
        ]

    unread = \case
      ParsedOk -> []
      ParseFailed _ _ -> []
      NotHaskellSource -> [moduleContextPath mf]

-- | The package phase: every package rule, over what the modules wrote for it,
-- and over what a build said about this package's modules.
runPackagePhase :: PackageName -> CompiledModules -> Query RunReport
runPackagePhase pkg compiled = do
  results <- traverse perRule (rulesAtLevel LevelPackage)
  annotations <- annotationsOfPackage pkg
  pure (layerReport LevelPackage (mconcat results) annotations)
  where
    perRule r = case ruleImpl r of
      PackageRule c -> packageCheckFindings c pkg compiled
      ModuleRule _ -> pure noResult
      ProjectRule _ -> pure noResult

-- | The project phase: every project rule, over what every module in every
-- package wrote for it, and over what a build said about all of them.
runProjectPhase :: NonEmpty PackageName -> CompiledModules -> Query RunReport
runProjectPhase expected compiled = do
  problems <- storeProblems expected compiled
  case problems of
    (err : _) -> pure (failedReport err)
    [] -> do
      results <- traverse perRule (rulesAtLevel LevelProject)
      report <- layerReport LevelProject (mconcat results) <$> storedAnnotations
      -- Counted here because this is the layer that sees every module, and
      -- counted at all because a run with no build behind it produces the same
      -- findings as a clean one and has asked the compiler nothing.
      answered <- liftIO (answeredForCount compiled)
      pure report {runReportStats = (runReportStats report) {runStatsCompiled = answered}}
  where
    perRule r = case ruleImpl r of
      ProjectRule c -> projectCheckFindings c compiled
      ModuleRule _ -> pure noResult
      PackageRule _ -> pure noResult

-- | Absent input is an error, never an empty set. Every failure mode here would
-- otherwise turn into a silently satisfied obligation: a package whose facts
-- never arrived, a module the cabal file declares and nothing could read, or a
-- module a build was supposed to have compiled and did not.
storeProblems :: NonEmpty PackageName -> CompiledModules -> Query [Text]
storeProblems expected compiled = do
  present <- packageNames
  otherVersion <- writtenByAnotherVersion
  modules <- storedModules
  declared <- traverse (\p -> (,) p <$> expectedModulesOf p) present
  uncovered <- liftIO (uncoveredModules compiled)
  -- By component, not by module name: every component with a @main-is@
  -- declares a module called Main, and covering one of them is not covering
  -- the others.
  let covered =
        M.fromListWith
          S.union
          [(storedModulePackage m, S.singleton (storedModuleModuleRef m)) | m <- modules]
  pure
    ( concat
        [ [ T.pack (unwords ["No facts for expected package", T.unpack (packageNameText p)])
          | p <- NE.toList expected,
            p `notElem` present
          ],
          ["The fact store was written by a different version of the tool." | otherVersion],
          [ T.pack
              ( unwords
                  [ "Package",
                    T.unpack (packageNameText p),
                    "declares module",
                    T.unpack (moduleKeyText (moduleRefModule ref)),
                    "in",
                    T.unpack (componentNameText (moduleRefComponent ref)),
                    "but its facts do not cover it"
                  ]
              )
          | (p, refs) <- declared,
            ref <- refs,
            not (S.member ref (M.findWithDefault S.empty p covered))
          ],
          [ T.pack (unwords ["Module", T.unpack (moduleKeyText (moduleRefModule (storedModuleModuleRef m))), "failed to parse"])
          | m <- modules,
            ParseFailed _ _ <- [storedModuleOutcome m]
          ],
          -- A build was given, so it answers for every module or it answers for
          -- none: a module it left out is one every rule is told nothing about,
          -- which reads exactly like a module there is nothing to say about.
          [ T.pack
              ( unwords
                  [ "No .hie file for",
                    T.unpack (relPathText rp) ++ ",",
                    "which a build that was given must cover.",
                    "Test code is not compiled unless a package set is told to,",
                    "and two components whose modules are both called Main need a directory each."
                  ]
              )
          | rp <- uncovered
          ]
        ]
    )

moduleChecks :: [Maybe CompiledModule -> ModuleContext -> CheckResult]
moduleChecks = [moduleCheckFindings c | r <- rulesAtLevel LevelModule, ModuleRule c <- [ruleImpl r]]

-- | Whether the module phase needs a @.hie@ file read for the module it is
-- about, which is whether any module rule is one that can look at one.
--
-- Asked of the registry rather than declared anywhere, so a rule that starts
-- taking the compiler's answer is a rule this notices, and one that stops is a
-- read that stops happening.
moduleLayerNeedsCompiler :: Bool
moduleLayerNeedsCompiler =
  any moduleCheckNeedsCompiler [c | r <- rulesAtLevel LevelModule, ModuleRule c <- [ruleImpl r]]

-- | What to hand the module phase for one module: the compiler's answer when
-- some rule there can use it, and nothing when none can, which is when reading
-- it would be work nobody asked for.
compiledForModuleLayer :: CompiledModules -> ModuleContext -> IO (Maybe CompiledModule)
compiledForModuleLayer compiled ctx =
  if moduleLayerNeedsCompiler
    then compiledModuleOf (moduleContextPath ctx) compiled
    else pure Nothing

-- | Each level judges exactly the annotations naming its own rules, which is
-- what keeps unused-annotation detection sound without a global pass.
annotationsAtLevel :: Level -> [AnnotationFact] -> [AnnotationFact]
annotationsAtLevel l = filter ((== l) . ruleLevel . ruleFor . annotationFactRule)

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
