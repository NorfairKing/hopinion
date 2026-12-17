{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | The commands, over everything else.
--
-- Every command takes the rule set it runs rather than reading one this module
-- knows, which is what lets a repository add rules and turn others off.
module Hopinion.Run
  ( HieDirectories (..),
    runPackageCommand,
    runProjectCommand,
    runRepositoryCommand,
    factsForFile,
    factsForSource,
    runModuleLayer,
    listRules,
    Explanation (..),
    explainRule,
    storeMigrations,
  )
where

import Control.Exception (evaluate, try)
import Control.Monad.IO.Class (liftIO)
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
import Hopinion.Facts.Component
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Outcome
import Hopinion.Facts.Package (PackageRole (..))
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression
import Hopinion.Facts.Version
import Hopinion.Parse
import Hopinion.Project
import Hopinion.Report
import Hopinion.Repository (RepositoryFileUnreadable (..), openRepository)
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Store
import Path (Abs, Dir, File, Path, Rel, toFilePath, (</>))
import Path.IO (ensureDir, resolveFile')
import Text.Colour (Chunk, blue, chunk, fore, red)
import UnliftIO.Async (pooledMapConcurrently)

-- | Where a run's store lives, which is in its output directory.
storeAt :: Path Abs Dir -> StoreLocation
storeAt out = StoreLocationOnDisk (out </> factsFile)

-- | Every table the envelope and the rules between them need.
--
-- Every rule this build has, not only the ones this run makes: a store crosses a
-- process boundary, so a table the package runs filled and the project run
-- never created is a merge with nowhere to put a row. An empty table costs a
-- row in the schema.
storeMigrations :: RuleSet -> [Migration]
storeMigrations rs = ruleMigrations (ruleSetRules rs ++ ruleSetTurnedOff rs)

runPackageCommand :: RuleSet -> HieDirectories -> SourceRoot -> Path Abs Dir -> Path Abs Dir -> IO Complaints
runPackageCommand rs hieDirs root dir out = do
  read' <- readPackageIn root dir
  case read' of
    Left err -> pure (failureComplaints [FailurePackageUnreadable (renderDiscoveryError err)])
    Right pm -> do
      ensureDir out
      withStore (storeMigrations rs) (storeAt out) $ do
        writeMeta
        (moduleReport, compiled) <- writePackage rs hieDirs root pm
        packageReport <- runPackagePhase rs (packageModelName pm) compiled
        pure (moduleReport <> packageReport)

-- | The project phase takes what the package phase produced, both halves of it:
-- the store to make more findings out of, and the findings already made, which
-- it unions in rather than deriving again.
runProjectCommand :: RuleSet -> HieDirectories -> [Path Abs Dir] -> [Text] -> Path Abs Dir -> IO Complaints
runProjectCommand rs hieDirs packageDirs expectedNames out = do
  earlier <- traverse readReportFrom packageDirs
  -- Before the merge, which copies column by column and would fail on a name
  -- rather than on the version that explains it.
  foreignFormats <- unreadableFormats packageDirs
  case (sequence earlier, repeatedDirs packageDirs ++ foreignFormats) of
    (_, refused@(_ : _)) -> pure (failureComplaints (map FailurePackageOutputRefused refused))
    (Left err, _) -> pure (failureComplaints [FailurePackageOutputRefused (renderReportDirError err)])
    (Right reports, []) -> do
      ensureDir out
      withStore (storeMigrations rs) (storeAt out) $ do
        writeMeta
        unmergeable <- concat <$> traverse (mergeStore . (</> factsFile)) packageDirs
        if not (null unmergeable)
          then pure (failureComplaints (map FailurePackageOutputRefused unmergeable))
          else do
            -- This process never saw the source, so the modules come from the
            -- merged facts, which is also what keeps both paths asking about
            -- one set.
            modules <- storedModules
            compiled <-
              liftIO
                ( compiledModulesFor
                    hieDirs
                    [ (moduleRefModule (storedModuleModuleRef m), unStoredPath (storedModulePath m))
                    | m <- modules,
                      ParseOutcomeOk <- [storedModuleOutcome m]
                    ]
                )
            projectReport <- projectReportFor rs (map PackageName expectedNames) compiled
            pure (mconcat (map fst reports) <> projectReport)

-- | Every package output whose facts this build of the tool cannot read.
unreadableFormats :: [Path Abs Dir] -> IO [Text]
unreadableFormats dirs = do
  stamps <- traverse (\d -> (,) d <$> storedFormatOf (d </> factsFile)) (nub dirs)
  pure
    [ T.pack
        ( unwords
            [ "The facts in",
              toFilePath dir,
              "were written in format",
              concat [maybe "no format at all" (show @Word) stamp, ","],
              "and this build of hopinion reads format",
              concat [show @Word (unFormatVersion currentFormatVersion), "."],
              "Build the package outputs and the project with one hopinion."
            ]
        )
    | (dir, stamp) <- stamps,
      stamp /= Just (unFormatVersion currentFormatVersion)
    ]

-- | Every package directory given more than once.
--
-- Repeated input is an error for the reason absent input is. A rule's facts are
-- rows with nothing to collide on, so a directory passed twice is every one of
-- its findings reported twice.
repeatedDirs :: [Path Abs Dir] -> [Text]
repeatedDirs dirs =
  [ T.pack
      ( unwords
          [ "The package output",
            toFilePath dir,
            "was given more than once, and its facts are rows rather than keyed entries,",
            "so every finding in it would be reported once per copy."
          ]
      )
  | dir <- nub dirs,
    length (filter (== dir) dirs) > 1
  ]

projectReportFor :: RuleSet -> [PackageName] -> CompiledModules -> Query Complaints
projectReportFor rs expected compiled = case NE.nonEmpty (nub (sort expected)) of
  Nothing -> pure (failureComplaints [FailureNoPackagesExpected])
  Just neExpected -> runProjectPhase rs neExpected compiled

-- | One file's facts, with the file standing in for the module name, so that
-- a test of the module layer does not reach around the extraction path a real
-- run uses.
factsForFile :: RuleSet -> Path Rel File -> [Text] -> ComponentKind -> IO ModuleContext
factsForFile rs file extensions component = do
  here <- resolveFile' (toFilePath file)
  src <- readSource here
  factsForSource rs file extensions component src

-- | The same, over source that is not on disk, which is what asking "would this
-- reformatted module attach its comments the same way" needs.
factsForSource :: RuleSet -> Path Rel File -> [Text] -> ComponentKind -> Text -> IO ModuleContext
factsForSource rs rp extensions component src = do
  let input =
        ParseInput
          { parseInputRelPath = rp,
            parseInputDefaultExtensions = extensions,
            parseInputSource = src
          }
  let extractInput =
        ExtractInput
          { extractInputModule = ModuleKey (relPathText rp),
            extractInputRelPath = rp,
            extractInputComponent = component,
            -- This is given a file rather than a package, so
            -- there is no cabal file to say which component claims it.
            extractInputComponentName = ComponentName "lib",
            -- Nor is there a package to say whether it is a gen package.
            extractInputPackageRole = PackageRoleMain,
            extractInputRole = ModuleRoleOther,
            extractInputRules = rs
          }
  parseHaskellModule input >>= \case
    Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
    Right parsed -> pure (extractModuleContext extractInput parsed)

-- | Every rule that will run, and the ones turned off said as such: "quiet"
-- and "not asked" are what a reader of this list is telling apart.
listRules :: RuleSet -> [Chunk]
listRules rs =
  concat
    ( map (line False) (ruleSetRules rs)
        ++ map (line True) (ruleSetTurnedOff rs)
    )
  where
    line off r =
      [ fore blue (chunk (unRuleId (ruleId r))),
        chunk "\t",
        if off then fore red (chunk "off") else chunk "runs",
        chunk "\t",
        chunk (levelText (ruleLevel r)),
        chunk "\n"
      ]

-- | What there is to say about a name somebody asked to have explained.
--
-- Two constructors rather than one 'Text', because the two end in different
-- places. An explanation is what the command was asked for. A name nothing
-- answers to is a question this build cannot answer, and answering it with
-- prose on the same stream and the same exit code leaves a caller unable to
-- tell the two apart.
data Explanation
  = ExplanationGiven ![Chunk]
  | ExplanationNoRuleCalled ![Chunk]

-- | What a rule asks for and why, whether or not this run makes it.
--
-- A rule this repository has turned off can still be explained, and is said to
-- be off rather than said not to exist: it is in this build, so calling it
-- missing would send a reader looking for a typo they did not make.
explainRule :: RuleSet -> RuleId -> Explanation
explainRule rs rid = case ruleNamed rs rid of
  Nothing ->
    ExplanationNoRuleCalled
      [ chunk "There is no rule called ",
        fore red (chunk (unRuleId rid)),
        chunk " in this build of hopinion.\n",
        chunk "Run list-rules to see the rules this build has.\n"
      ]
  Just r ->
    ExplanationGiven
      ( concat
          [ [fore blue (chunk (unRuleId (ruleId r))), chunk "\n"],
            [chunk (ruleText r), chunk "\n"],
            [chunk (T.concat ["Why: ", ruleWhy r]), chunk "\n"],
            [chunk (T.concat ["Instead: ", ruleFix r]), chunk "\n"],
            [ chunk (T.concat ["Level: ", levelText (ruleLevel r)]),
              chunk "\n"
            ],
            turnedOff
          ]
      )
    where
      turnedOff :: [Chunk]
      turnedOff =
        [ fore red (chunk "This repository has turned it off in hopinion.yaml, so this run does not make it.\n")
        | useOf rs rid == Just RuleUseTurnedOff
        ]

-- | One package, read once: the module phase over every module in it, writing
-- what the later phases need and returning what the module rules found.
--
-- What a build said comes back with it, since the package phase is about to
-- want all of it.
writePackage :: RuleSet -> HieDirectories -> SourceRoot -> PackageModel -> Query (Complaints, CompiledModules)
writePackage rs hieDirs root pm = do
  contexts <- liftIO (readModules rs pm)
  -- One deferred read per module, which the package phase checks and its rules
  -- then ask.
  compiled <-
    liftIO
      ( compiledModulesFor
          hieDirs
          [ (moduleContextModule ctx, moduleContextPath ctx)
          | ctx <- contexts,
            ParseOutcomeOk <- [moduleContextOutcome ctx]
          ]
      )
  unread <- liftIO (unreadSuppressionsOf rs root pm)
  writePackageEnvelope
    pkg
    (packageModelRole pm)
    (packageModelCabal pm)
    [ ModuleRef
        { moduleRefComponent = componentModelName c,
          moduleRefModule = m
        }
    | c <- packageModelComponents pm,
      m <- componentModelDeclaredModules c
    ]
  mapM_ writeContext contexts
  pure
    ( mconcat (map (runModuleLayer rs) contexts) <> unread,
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
-- Reading is the whole cost of a run and modules do not depend on each other,
-- so this is the one place worth spending cores on. The store is written
-- afterwards, in one thread, in declaration order.
--
-- A pool rather than a thread per module: one parse per module in flight would
-- make a run's residency the repository's. @unliftio@ sizes the pool by the
-- capabilities the runtime was given, which is what @-N8@ in the executable's
-- options is choosing.
readModules :: RuleSet -> PackageModel -> IO [ModuleContext]
readModules rs pm =
  pooledMapConcurrently
    (uncurry (moduleContextFor rs pm))
    [(cm, mm) | cm <- packageModelComponents pm, mm <- componentModelModules cm]

moduleContextFor :: RuleSet -> PackageModel -> ComponentModel -> ModuleModel -> IO ModuleContext
moduleContextFor rs pm cm mm = do
  let extractInput =
        ExtractInput
          { extractInputModule = moduleModelKey mm,
            extractInputRelPath = moduleModelRelPath mm,
            extractInputComponent = componentModelKind cm,
            extractInputComponentName = componentModelName cm,
            extractInputPackageRole = packageModelRole pm,
            extractInputRole = moduleModelRole mm,
            extractInputRules = rs
          }
  case moduleModelSource mm of
    ModuleSourcePreprocessed -> pure (preprocessedModuleContext extractInput)
    ModuleSourceHaskell -> do
      src <- readSource (moduleModelFile mm)
      let input =
            ParseInput
              { parseInputRelPath = moduleModelRelPath mm,
                parseInputDefaultExtensions = componentModelDefaultExtensions cm,
                parseInputSource = src
              }
      parseHaskellModule input >>= \case
        Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
        -- Evaluated here, in the pool, because the context's fields are strict
        -- and one of them is the walk over the module, which costs about what
        -- the parse did.
        -- Returned unevaluated, it would be walked by whoever first looks.
        Right parsed -> evaluate (extractModuleContext extractInput parsed)

-- | One level's verdict: what its rules found, with its own suppressions given
-- the chance to answer for it.
--
-- The three layers differ only in what they run over and where their
-- suppressions live, so this is built once here.
layerComplaints :: RuleSet -> Level -> CheckResult -> [AnnotationFact] -> Complaints
layerComplaints rs level result inScope =
  let sup = applySuppression (annotationsAtLevel rs level inScope) (unCheckResult result)
   in complaintsOf
        ( concat
            [ map ComplaintFinding (suppressionRemaining sup),
              map ComplaintUnused (suppressionUnused sup),
              map ComplaintOverBroad (suppressionOverBroad sup)
            ]
        )

-- | The module phase for one module, over what the parser saw.
--
-- A module that did not parse is a failure of the run rather than a module with
-- nothing wrong in it. One whose source is a preprocessor's input holds no
-- Haskell, so no rule runs over it and there is nothing to say about it.
runModuleLayer :: RuleSet -> ModuleContext -> Complaints
runModuleLayer rs mf =
  layerComplaints rs LevelModule (resultFor (moduleContextSyntax mf)) (moduleContextAnnotations mf)
    <> complaintsOf
      ( map ComplaintProblem (moduleContextAnnotationProblems mf)
          ++ map ComplaintFailure (failures (moduleContextOutcome mf))
      )
  where
    resultFor = \case
      ModuleSyntaxParsed parsed nodes ->
        foldMap (\c -> moduleCheckFindings c mf parsed nodes) (moduleChecks rs)
      ModuleSyntaxFailed _ _ -> noResult
      ModuleSyntaxNotHaskellSource -> noResult

    failures = \case
      ParseOutcomeOk -> []
      ParseOutcomeNotHaskellSource -> []
      ParseOutcomeFailed pos msg ->
        [ FailureModuleDidNotParse
            ParseFailure
              { parseFailurePath = moduleContextPath mf,
                parseFailurePosition = pos,
                parseFailureMessage = msg
              }
        ]

-- | The package phase: every package rule, over what the modules wrote for it,
-- and over what a build said about this package's modules.
--
-- None of them when the build cannot answer for one of those modules, and each
-- such module reported: a rule told nothing about a module reads it exactly
-- like a module with nothing to say.
-- The facts are written all the same, since the project phase reads them.
--
-- Reported here and not left to the project phase, because the two do not look
-- in the same directories: a package is given its own package's build, and the
-- project every package's.
-- So the project phase can answer for a module from another package's file
-- (issue #77), and a package phase that stayed silent would let that run pass.
-- The price is that a run's report can say one module twice, once from each
-- phase, since the project command appends the packages' complaints to its own
-- as they are.
runPackagePhase :: RuleSet -> PackageName -> CompiledModules -> Query Complaints
runPackagePhase rs pkg compiled = do
  unanswered <- liftIO (artifactProblems compiled)
  if not (null unanswered)
    then pure (failureComplaints (map artifactFailure unanswered))
    else do
      results <- traverse perRule (rulesAtLevel rs LevelPackage)
      annotations <- annotationsOfPackage pkg
      pure (layerComplaints rs LevelPackage (mconcat results) annotations)
  where
    perRule r = case ruleImpl r of
      RuleImplPackage c -> packageCheckFindings c pkg compiled
      RuleImplModule _ -> pure noResult
      RuleImplProject _ -> pure noResult
      RuleImplRepository _ -> pure noResult

-- | The project phase: every project rule, over what every module in every
-- package wrote for it, and over what a build said about all of them.
--
-- None of them when the build cannot answer for one of those modules, and each
-- such module reported.
runProjectPhase :: RuleSet -> NonEmpty PackageName -> CompiledModules -> Query Complaints
runProjectPhase rs expected compiled = do
  problems <- storeProblems rs expected
  unanswered <- liftIO (artifactProblems compiled)
  -- Every problem, not the first: a build that missed a dozen modules names a
  -- dozen, which at a rebuild apiece is one fix rather than twelve.
  if not (null problems && null unanswered)
    then pure (failureComplaints (map FailureFactsIncomplete problems ++ map artifactFailure unanswered))
    else do
      results <- traverse perRule (rulesAtLevel rs LevelProject)
      layerComplaints rs LevelProject (mconcat results) <$> storedAnnotations
  where
    perRule r = case ruleImpl r of
      RuleImplProject c -> projectCheckFindings c compiled
      RuleImplModule _ -> pure noResult
      RuleImplPackage _ -> pure noResult
      RuleImplRepository _ -> pure noResult

-- | The repository command: every rule about the repository's files, over the
-- repository at this directory.
--
-- A command of its own, run once per repository over its whole tree, so that
-- the commands over the code do not depend on files only these rules read.
--
-- No suppressions are judged here, because none can name these rules: what
-- they find is in no module, and the suppression parser refuses one that tries.
runRepositoryCommand :: RuleSet -> Path Abs Dir -> IO Complaints
runRepositoryCommand rs dir = do
  repo <- openRepository dir
  -- One rule at a time, so that a file one rule could not read costs that
  -- rule's findings and no other's.
  let checked :: RepositoryCheck -> IO Complaints
      checked c = do
        result <- try (unRepositoryCheck c repo)
        pure $ case result of
          Left unreadable -> failureComplaints [FailureRepositoryFileUnreadable (unRepositoryFileUnreadable unreadable)]
          Right found -> complaintsOf (map ComplaintRepositoryFinding found)
  -- Two rules that could not read one file are one failure to read it.
  results <- traverse checked [c | r <- rulesAtLevel rs LevelRepository, RuleImplRepository c <- [ruleImpl r]]
  pure (complaintsOf (nub (concatMap unComplaints results)))

-- | A build was given, so it answers for every module or it answers for none: a
-- module it did not answer for is one every rule is told nothing about, which
-- reads exactly like a module there is nothing to say about.
artifactFailure :: ArtifactProblem -> Failure
artifactFailure = \case
  ArtifactProblemAbsent rp missing -> FailureArtifactAbsent rp missing
  ArtifactProblemUnusable u -> FailureArtifactsRefused (renderUnusableArtifacts u)

-- | Absent input is an error, never an empty set. Every failure mode here would
-- otherwise turn into a silently satisfied obligation: a package whose facts
-- never arrived, or a module the cabal file declares and nothing could read.
storeProblems :: RuleSet -> NonEmpty PackageName -> Query [StoreProblem]
storeProblems rs expected = do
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
        [ [ StoreProblemNoFactsForPackage p
          | p <- NE.toList expected,
            p `notElem` present
          ],
          [StoreProblemFactsFromAnotherVersion | otherVersion],
          [ StoreProblemPackageDoesNotCover p ref
          | (p, refs) <- declared,
            ref <- refs,
            not (S.member ref (M.findWithDefault S.empty p covered))
          ],
          [ StoreProblemModuleDidNotParse (moduleRefModule (storedModuleModuleRef m))
          | m <- modules,
            ParseOutcomeFailed _ _ <- [storedModuleOutcome m]
          ],
          -- The package runs and this one are separate processes and can be
          -- given different rule sets. A suppression naming a rule this run does
          -- not run belongs to no level, so it would neither answer for anything
          -- nor be reported unused. Both ways of not running it, since the
          -- parser refuses either and this never saw the comment to say which.
          [ StoreProblemSuppressionNamesRuleNotRun (annotationFactRule a)
          | a <- annotations,
            useOf rs (annotationFactRule a) /= Just RuleUseRuns
          ]
        ]
    )

moduleChecks :: RuleSet -> [ModuleCheck]
moduleChecks rs = [c | r <- rulesAtLevel rs LevelModule, RuleImplModule c <- [ruleImpl r]]

-- | Each level judges exactly the annotations naming its own rules, which keeps
-- unused-annotation detection sound without a global pass. A rule this set does
-- not run has no level, so its suppressions are reported by 'storeProblems' and
-- by the suppression parser instead.
annotationsAtLevel :: RuleSet -> Level -> [AnnotationFact] -> [AnnotationFact]
annotationsAtLevel rs l =
  filter ((== Just l) . fmap ruleLevel . ruleFor rs . annotationFactRule)

-- | Every suppression this package writes in a file no rule is run over.
--
-- Two kinds of file and one consequence. A file under a source directory that
-- no component claims is read by nothing, and a preprocessor's input holds no
-- Haskell until a build makes some. A rule that is never run over a file
-- reports nothing in it, so a suppression written in one answers for nothing
-- and always will. That is the verdict 'applySuppression' reaches for a
-- suppression whose rule ran and found nothing, and it is reported as the same
-- complaint.
--
-- No layer can reach these, because a layer judges the annotations of the
-- modules it read and neither kind of file is one of those. Both kinds are
-- judged here rather than one here and one wherever it happened to be noticed,
-- since what they have in common is the whole of what there is to say.
unreadSuppressionsOf :: RuleSet -> SourceRoot -> PackageModel -> IO Complaints
unreadSuppressionsOf rs root pm = do
  unclaimed <- unclaimedSourceFiles pm
  mconcat <$> traverse judged [(rp, f) | f <- unclaimed ++ preprocessed, Just rp <- [relPathIn root f]]
  where
    preprocessed :: [Path Abs File]
    preprocessed =
      [ moduleModelFile mm
      | c <- packageModelComponents pm,
        mm <- componentModelModules c,
        ModuleSourcePreprocessed <- [moduleModelSource mm]
      ]

    judged :: (Path Rel File, Path Abs File) -> IO Complaints
    judged (rp, file) = do
      contents <- readSource file
      let (unused, problems) = unreadSuppressionsIn rs rp contents
      pure (complaintsOf (map ComplaintUnused unused ++ map ComplaintProblem problems))
