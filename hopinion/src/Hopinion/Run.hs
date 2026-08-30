{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands, over everything else.
--
-- @check@ and the split package-plus-project path share their layers but not
-- their plumbing: @check@ still round-trips facts through the codec in memory,
-- so the property that the two produce identical findings stays capable of
-- catching a fact that a project rule needs and extraction does not serialise.
--
-- Every command takes the rule set it is to run, rather than reading a list
-- this module knows. That is what a repository adding rules of its own and
-- turning some of these off amounts to, and it is also what keeps the halves of
-- a split run honest: the set that produced a report is the set that renders it
-- and the set a suppression is judged against.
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
import Control.Exception (try)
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
import Hopinion.Store
import Path (Abs, Dir, File, Path, Rel, toFilePath)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))

-- | Every table the envelope and the rules between them need.
--
-- Every rule this build has, not only the ones this run makes. A store crosses
-- a process boundary, so its shape has to be a property of the executable and
-- not of what the repository switched on: the package runs write their facts
-- and the project run merges them, and a table one of them has and the other
-- does not is a merge with nowhere to put a row.
--
-- That is not hypothetical. Turning a rule off between the two, which a
-- repository does by writing one file that both read, used to leave the project
-- store without the table the package stores had filled, and the merge died
-- inside SQLite saying `no such table` before the run had written a report.
--
-- An empty table costs a row in the schema and nothing else.
storeMigrations :: RuleSet -> [Migration]
storeMigrations rs = ruleMigrations (ruleSetRules rs ++ ruleSetTurnedOff rs)

-- | The whole project in one process, which is the development loop.
--
-- One store with nowhere to put it, so the phases run over exactly the code the
-- layered path runs over, and the two can be asserted to agree.
runCheck :: RuleSet -> HieDirectories -> SourceRoot -> IO RunReport
runCheck rs hieDirs root =
  reportingArtifactProblems $
    withPackages root $ \models ->
      withMemoryStore (storeMigrations rs) $ do
        writeMeta
        written <- traverse (writePackage rs hieDirs root) models
        -- One value per module, handed to each phase at that phase's own scope,
        -- so a module some rule asks about is read once for all three of them
        -- and a module nothing asks about is never read at all.
        let byPackage = M.fromList (zip (map packageModelName models) (map snd written))
        names <- packageNames
        packageReports <- traverse (\n -> runPackagePhase rs n (M.findWithDefault mempty n byPackage)) names
        projectReport <- projectReportFor rs names (mconcat (map snd written))
        pure (mconcat (map fst written) <> mconcat packageReports <> projectReport)

runPackageCommand :: RuleSet -> HieDirectories -> SourceRoot -> Path Abs Dir -> Maybe FilePath -> IO RunReport
runPackageCommand rs hieDirs root dir mOut = reportingArtifactProblems $ do
  eModels <- discoverPackages root dir
  case eModels of
    Left err -> pure (failedReport [err])
    Right [] -> pure (failedReport [T.pack (unwords ["No cabal file under", toFilePath dir])])
    Right (pm : _) -> do
      traverse_ (createDirectoryIfMissing True) mOut
      withStore (storeMigrations rs) (maybe ":memory:" (</> factsFile) mOut) $ do
        writeMeta
        (moduleReport, compiled) <- writePackage rs hieDirs root pm
        packageReport <- runPackagePhase rs (packageModelName pm) compiled
        pure (moduleReport <> packageReport)

-- | The project phase takes what the package phase produced, both halves of it:
-- the store to make more findings out of, and the findings already made, which
-- it unions in rather than deriving again.
runProjectCommand :: RuleSet -> HieDirectories -> [FilePath] -> [Text] -> Maybe FilePath -> IO RunReport
runProjectCommand rs hieDirs packageDirs expectedNames mOut = reportingArtifactProblems $ do
  earlier <- traverse readReportFrom packageDirs
  -- Before the merge rather than after it, because a merge copies a store
  -- column by column and one from another format has columns this build has
  -- never heard of.
  foreignFormats <- unreadableFormats packageDirs
  case (sequence earlier, repeatedDirs packageDirs ++ foreignFormats) of
    (_, refused@(_ : _)) -> pure (failedReport refused)
    (Left err, _) -> pure (failedReport [err])
    (Right reports, []) -> do
      traverse_ (createDirectoryIfMissing True) mOut
      withStore (storeMigrations rs) (maybe ":memory:" (</> factsFile) mOut) $ do
        writeMeta
        unmergeable <- concat <$> traverse (mergeStore . (</> factsFile)) packageDirs
        if not (null unmergeable)
          then pure (failedReport unmergeable)
          else do
            -- This process never saw the source, so the modules to look up come
            -- from the merged facts. That is also what keeps this path and the
            -- one-process path asking about the same set.
            modules <- storedModules
            -- Only the modules that were read as Haskell, because a build is
            -- held to covering what this tool read and it read nothing of the
            -- others.
            compiled <-
              liftIO
                ( compiledModulesFor
                    hieDirs
                    [ (moduleRefModule (storedModuleModuleRef m), storedModulePath m)
                    | m <- modules,
                      ParsedOk <- [storedModuleOutcome m]
                    ]
                )
            projectReport <- projectReportFor rs (map PackageName expectedNames) compiled
            pure (mconcat (map fst reports) <> projectReport)

-- | A build that could not answer for a module it was held to covering is
-- something the tool could not tell, so it belongs in the report beside
-- everything else it could not tell.
--
-- Producing a report succeeds whatever is in it, and only judging one fails.
-- Letting this out as an exception broke that: the run died before it had
-- written anything, so the derivation that was meant to leave a report behind
-- left nothing, and the reader of a failed check had no report to read.
reportingArtifactProblems :: IO RunReport -> IO RunReport
reportingArtifactProblems act = do
  result <- try act
  pure $ case result of
    Left (ArtifactProblem t) -> failedReport [t]
    Right report -> report

-- | Every package output whose facts this build of the tool cannot read.
unreadableFormats :: [FilePath] -> IO [Text]
unreadableFormats dirs = do
  stamps <- traverse (\d -> (,) d <$> storedFormatOf (d </> factsFile)) (nub dirs)
  pure
    [ T.pack
        ( unwords
            [ "The facts in",
              dir,
              "were written in format",
              maybe "no format at all" show stamp ++ ",",
              "and this build of hopinion reads format",
              show (formatVersionInt currentFormatVersion) ++ ".",
              "Build the package outputs and the project with one hopinion."
            ]
        )
    | (dir, stamp) <- stamps,
      stamp /= Just (formatVersionInt currentFormatVersion)
    ]

-- | Every package directory given more than once.
--
-- Repeated input is an error for the same reason absent input is. The envelope
-- tables are keyed on what they are about and would ignore the second copy, but
-- a rule's own facts are rows with nothing to collide on, so a directory passed
-- twice is every one of its findings reported twice.
repeatedDirs :: [FilePath] -> [Text]
repeatedDirs dirs =
  [ T.pack
      ( unwords
          [ "The package output",
            dir,
            "was given more than once, and its facts are rows rather than keyed entries,",
            "so every finding in it would be reported once per copy."
          ]
      )
  | dir <- nub dirs,
    length (filter (== dir) dirs) > 1
  ]

projectReportFor :: RuleSet -> [PackageName] -> CompiledModules -> Query RunReport
projectReportFor rs expected compiled = case NE.nonEmpty (nub (sort expected)) of
  Nothing -> pure (failedReport ["The project layer was given no packages to expect."])
  Just neExpected -> runProjectPhase rs neExpected compiled

-- | One module, for an editor or for debugging the parser. The context comes
-- from flags rather than from a cabal file, so this command never needs to
-- discover anything.
runModuleCommand :: RuleSet -> Path Rel File -> [Text] -> ComponentKind -> IO RunReport
runModuleCommand rs file extensions component =
  runModuleLayer rs <$> factsForFile rs file extensions component

-- | One file's facts, with the file itself standing in for the module name.
-- Used by the module command and by the tests, so that neither reaches around
-- the extraction path the real run uses.
factsForFile :: RuleSet -> Path Rel File -> [Text] -> ComponentKind -> IO ModuleContext
factsForFile rs file extensions component = do
  src <- readSource (toFilePath file)
  factsForSource rs (RelPath file) extensions component src

-- | The same, over source that is not on disk, which is what asking "would this
-- reformatted module attach its comments the same way" needs.
factsForSource :: RuleSet -> RelPath -> [Text] -> ComponentKind -> Text -> IO ModuleContext
factsForSource rs rp extensions component src = do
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
            extractInputComponentName = ComponentName "lib",
            extractInputRules = rs
          }
  parseHaskellModule input >>= \case
    Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
    Right parsed -> pure (extractModuleContext extractInput parsed)

-- | Every rule that will run, and the ones this repository has turned off said
-- as such, because "quiet" and "not asked" are the two things a reader of this
-- list is trying to tell apart.
listRules :: RuleSet -> Text
listRules rs =
  T.unlines
    ( map (line "runs") (ruleSetRules rs)
        ++ map (line "off") (ruleSetTurnedOff rs)
    )
  where
    line standing r =
      T.intercalate
        "\t"
        [ ruleIdText (ruleId r),
          standing,
          levelText (ruleLevel r),
          classText (ruleClass r),
          guideRefFile (ruleGuide r)
        ]

explainRule :: RuleSet -> RuleId -> Text
explainRule rs rid = case ruleFor rs rid of
  Nothing ->
    T.unlines
      [ T.concat ["There is no rule called ", ruleIdText rid, " in this build of hopinion."],
        "Run list-rules to see the ones there are."
      ]
  Just r ->
    T.unlines
      [ ruleIdText (ruleId r),
        ruleText r,
        ruleWhy r,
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
    Left err -> pure (failedReport [err])
    Right models -> act models

-- | One package, read once: the module phase over every module in it, writing
-- what the later phases need into the store and returning what the module rules
-- already found.
--
-- What a build said about this package's modules comes back with it, because
-- each module read its own on the way past and the package phase is about to
-- want all of them.
writePackage :: RuleSet -> HieDirectories -> SourceRoot -> PackageModel -> Query (RunReport, CompiledModules)
writePackage rs hieDirs root pm = do
  contexts <- liftIO (readModules rs (packageModelComponents pm))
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
  pure
    ( mconcat (map (runModuleLayer rs) contexts) <> complaintsReport (complaintsOf (map ComplaintProblem stray)),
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
      mapM_ (\r -> carryOf r pkg ctx) (ruleSetRules rs)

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
readModules :: RuleSet -> [ComponentModel] -> IO [ModuleContext]
readModules rs components = do
  capabilities <- getNumCapabilities
  let work = [(cm, mm) | cm <- components, mm <- componentModelModules cm]
  concat <$> mapConcurrently (traverse (uncurry (moduleContextFor rs))) (chunksOf capabilities work)

-- | Into at most @n@ contiguous pieces, as evenly as the length allows.
chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs
  | n <= 1 = [xs]
  | otherwise =
      let size = max 1 ((length xs + n - 1) `div` n)
          go [] = []
          go ys = let (here, rest) = splitAt size ys in here : go rest
       in go xs

moduleContextFor :: RuleSet -> ComponentModel -> ModuleModel -> IO ModuleContext
moduleContextFor rs cm mm = do
  let extractInput =
        ExtractInput
          { extractInputModule = moduleModelKey mm,
            extractInputRelPath = moduleModelRelPath mm,
            extractInputComponent = componentModelKind cm,
            extractInputComponentName = componentModelName cm,
            extractInputRules = rs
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
layerReport :: RuleSet -> Level -> CheckResult -> [AnnotationFact] -> RunReport
layerReport rs level result inScope =
  let annotations = annotationsAtLevel rs level inScope
      sup = applySuppression annotations (checkResultFindings result)
   in RunReport
        { runReportComplaints =
            complaintsOf
              ( concat
                  [ map ComplaintFinding (suppressionRemaining sup),
                    map ComplaintUnused (suppressionUnused sup),
                    map ComplaintOverBroad (suppressionOverBroad sup)
                  ]
              ),
          runReportStats =
            RunStats
              { runStatsUnread = [],
                runStatsCompiled = 0,
                runStatsAnnotations = annotations,
                runStatsRulesRun = S.fromList (map ruleId (rulesAtLevel rs level))
              }
        }

-- | The module phase for one module, over what the parser saw.
--
-- A module the rules cannot run over is not a module they know nothing about,
-- because those are two different things and only one of them is this tool's
-- to report. A module that did not parse is a failure of the run, said with
-- the position and the message the parser gave. A module whose source is a
-- preprocessor's input holds no Haskell, so the Haskell rules have nothing to
-- say about it and say nothing; 'runStatsUnread' is what keeps that from
-- reading as compliance.
runModuleLayer :: RuleSet -> ModuleContext -> RunReport
runModuleLayer rs mf =
  let report = layerReport rs LevelModule (resultFor (moduleContextOutcome mf)) (moduleContextAnnotations mf)
   in report
        { runReportComplaints =
            runReportComplaints report
              <> complaintsOf
                ( map ComplaintProblem (moduleContextAnnotationProblems mf)
                    ++ map ComplaintFailure (failures (moduleContextOutcome mf))
                ),
          runReportStats = (runReportStats report) {runStatsUnread = unread (moduleContextOutcome mf)}
        }
  where
    resultFor = \case
      ParsedOk -> foldMap (\c -> c mf) (moduleChecks rs)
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
runPackagePhase :: RuleSet -> PackageName -> CompiledModules -> Query RunReport
runPackagePhase rs pkg compiled = do
  results <- traverse perRule (rulesAtLevel rs LevelPackage)
  annotations <- annotationsOfPackage pkg
  pure (layerReport rs LevelPackage (mconcat results) annotations)
  where
    perRule r = case ruleImpl r of
      PackageRule c -> packageCheckFindings c pkg compiled
      ModuleRule _ -> pure noResult
      ProjectRule _ -> pure noResult

-- | The project phase: every project rule, over what every module in every
-- package wrote for it, and over what a build said about all of them.
runProjectPhase :: RuleSet -> NonEmpty PackageName -> CompiledModules -> Query RunReport
runProjectPhase rs expected compiled = do
  -- Asked once and used twice: which modules a build did not account for is
  -- both the failure below and, subtracted from what was read, the count of
  -- what it did account for.
  uncovered <- liftIO (uncoveredModules compiled)
  problems <- storeProblems rs expected uncovered
  -- Every problem, not the first. They are all reasons this run could not
  -- conclude anything, and a build that missed a dozen modules names a dozen
  -- rather than one per attempt, which at a rebuild apiece is the difference
  -- between one fix and twelve.
  if not (null problems)
    then pure (failedReport problems)
    else do
      results <- traverse perRule (rulesAtLevel rs LevelProject)
      report <- layerReport rs LevelProject (mconcat results) <$> storedAnnotations
      -- Counted here because this is the layer that sees every module, and
      -- counted at all because a run with no build behind it produces the same
      -- findings as a clean one and has asked the compiler nothing.
      answered <- liftIO (answeredCount compiled uncovered)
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
storeProblems :: RuleSet -> NonEmpty PackageName -> [RelPath] -> Query [Text]
storeProblems rs expected uncovered = do
  present <- packageNames
  otherVersion <- writtenByAnotherVersion
  modules <- storedModules
  annotations <- storedAnnotations
  declared <- traverse (\p -> (,) p <$> expectedModulesOf p) present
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
          ["The fact store was written in a different format than this build of the tool reads." | otherVersion],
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
          -- The package runs and this one are separate processes and can be
          -- given separate rule sets, which is a thing to be wrong about now
          -- that the set is a repository's to choose. A suppression naming a
          -- rule this run does not run belongs to no level, so it would neither
          -- answer for anything nor be reported unused, which is the silent
          -- accumulation the whole mechanism exists to stop.
          --
          -- Both ways of not running it, because a suppression read from source
          -- is refused for either and one read from facts has to be too. The
          -- parser said which; this cannot, since it never saw the comment, so
          -- it says what it does know.
          [ T.pack
              ( unwords
                  [ "A suppression in the facts names",
                    T.unpack (ruleIdText (annotationFactRule a)) ++ ",",
                    "which this run does not run.",
                    "The package outputs and this run were given different rule sets."
                  ]
              )
          | a <- annotations,
            useOf rs (annotationFactRule a) /= Just RuleRuns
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

moduleChecks :: RuleSet -> [ModuleContext -> CheckResult]
moduleChecks rs = [moduleCheckFindings c | r <- rulesAtLevel rs LevelModule, ModuleRule c <- [ruleImpl r]]

-- | Each level judges exactly the annotations naming its own rules, which is
-- what keeps unused-annotation detection sound without a global pass.
--
-- A rule this set does not run has no level, so its suppressions reach no
-- layer. They do not go quiet: 'storeProblems' reports one naming a rule this
-- run has never heard of, and the suppression parser refuses one naming a rule
-- this repository has turned off.
annotationsAtLevel :: RuleSet -> Level -> [AnnotationFact] -> [AnnotationFact]
annotationsAtLevel rs l =
  filter ((== Just l) . fmap ruleLevel . ruleFor rs . annotationFactRule)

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
