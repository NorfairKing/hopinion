{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands, over everything else.
--
-- Every command takes the rule set it runs rather than reading one this module
-- knows, which is what lets a repository add rules of its own.
module Hopinion.Run
  ( runCheck,
    runCheckWithoutChoices,
    runModuleCommand,
    factsForFile,
    factsForSource,
    runModuleLayer,
    listRules,
    Explanation (..),
    explainRule,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Annotation
import Hopinion.Choices (choicesDisabled, readChoicesIn, renderChoicesFileError)
import Hopinion.Extract
import Hopinion.Facts
import Hopinion.Parse
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Hopinion.Store
import Path (File, Path, Rel, toFilePath)
import Path.IO (resolveFile')
import Text.Colour (Chunk, TerminalCapabilities (..), blue, chunk, cyan, fore, red, renderChunksText)
import UnliftIO.Async (pooledMapConcurrently)

-- | The whole project in one process, which is the only way to run so far.
--
-- Narrows the given set by what the repository decided, this being the command
-- handed a repository and so the one that can find its file. A file that is
-- there and wrong is a complaint like any other.
runCheck :: RuleSet -> SourceRoot -> IO Complaints
runCheck given root = do
  decided <- readChoicesIn (sourceRootDir root)
  case decided of
    Left err ->
      pure (complaintsOf [ComplaintFailure (ChoicesRefused (renderChoicesFileError err))])
    Right choices -> case withoutRules (choicesDisabled choices) given of
      Left err ->
        pure
          ( complaintsOf
              [ ComplaintFailure
                  (RuleSetRefused (renderChunksText WithoutColours (renderRuleSetError err)))
              ]
          )
      Right rs -> runCheckWithoutChoices rs root

-- | The same, over the rule set exactly as given.
--
-- Exported so a test can ask what a run would have said without the file, which
-- is what makes a test of the file about the file.
runCheckWithoutChoices :: RuleSet -> SourceRoot -> IO Complaints
runCheckWithoutChoices rs root =
  withPackages root $ \models ->
    withMemoryStore (ruleMigrations (ruleSetRules rs ++ ruleSetTurnedOff rs)) $ do
      written <- traverse (writePackage rs root) models
      names <- packageNames
      packageComplaints <- traverse (runPackagePhase rs) names
      pure (mconcat written <> mconcat packageComplaints)

-- | One package, read once: the module phase over every module in it, writing
-- what the package phase needs and returning what the module rules found.
writePackage :: RuleSet -> SourceRoot -> PackageModel -> Query Complaints
writePackage rs root pm = do
  contexts <- liftIO (readModules rs (packageModelComponents pm))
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
  pure (mconcat (map (runModuleLayer rs) contexts) <> complaintsOf (map ComplaintProblem stray))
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

-- | The package phase: every package rule, over what the modules wrote for it.
runPackagePhase :: RuleSet -> PackageName -> Query Complaints
runPackagePhase rs pkg = do
  results <- traverse perRule (rulesAtLevel rs LevelPackage)
  annotations <- annotationsOfPackage pkg
  pure (layerComplaints rs LevelPackage (mconcat results) annotations)
  where
    perRule r = case ruleImpl r of
      PackageRule c -> packageCheckFindings c pkg
      ModuleRule _ -> pure noResult

withPackages :: SourceRoot -> ([PackageModel] -> IO Complaints) -> IO Complaints
withPackages root act = do
  eModels <- discoverPackages root (sourceRootDir root)
  case eModels of
    Left err ->
      pure (complaintsOf [ComplaintFailure (RepositoryUnreadable (renderDiscoveryError err))])
    Right models -> act models

-- | Every module of every component, read in parallel.
--
-- Reading is the whole cost of a run and modules do not depend on each other,
-- so this is the one place worth spending cores on.
--
-- A pool rather than a thread per module: one parse per module in flight would
-- make a run's residency the repository's. @unliftio@ sizes the pool by the
-- capabilities the runtime was given, which is what @-N8@ in the executable's
-- options is choosing.
readModules :: RuleSet -> [ComponentModel] -> IO [ModuleContext]
readModules rs components =
  pooledMapConcurrently
    (uncurry (moduleContextFor rs))
    [(cm, mm) | cm <- components, mm <- componentModelModules cm]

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
      src <- readSource (moduleModelFile mm)
      let input =
            ParseInput
              { parseInputRelPath = moduleModelRelPath mm,
                parseInputDefaultExtensions = componentModelDefaultExtensions cm,
                parseInputSource = src
              }
      parseHaskellModule input >>= \case
        Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
        Right parsed -> pure (extractModuleContext extractInput parsed)

-- | What every rule makes of one module.
--
-- A module that did not parse is a failure of the run rather than a module with
-- nothing wrong in it. One whose source is a preprocessor's input holds no
-- Haskell, so no rule runs over it and there is nothing to say about it.
runModuleLayer :: RuleSet -> ModuleContext -> Complaints
runModuleLayer rs mf =
  let sup =
        applySuppression
          (moduleContextAnnotations mf)
          (checkResultFindings (resultFor (moduleContextOutcome mf)))
   in complaintsOf
        ( concat
            [ map ComplaintFinding (suppressionRemaining sup),
              map ComplaintUnused (suppressionUnused sup),
              map ComplaintOverBroad (suppressionOverBroad sup),
              map ComplaintProblem (moduleContextAnnotationProblems mf),
              map ComplaintFailure (failures (moduleContextOutcome mf))
            ]
        )
  where
    resultFor = \case
      ParsedOk -> foldMap (\c -> c mf) [moduleCheckFindings c | r <- rulesAtLevel rs LevelModule, ModuleRule c <- [ruleImpl r]]
      ParseFailed _ _ -> noResult
      NotHaskellSource -> noResult

    failures = \case
      ParseFailed pos msg ->
        [ ModuleDidNotParse
            ParseFailure
              { parseFailurePath = moduleContextPath mf,
                parseFailurePosition = pos,
                parseFailureMessage = msg
              }
        ]
      _ -> []

-- | One module, for an editor or for debugging the parser. The context comes
-- from flags rather than from a cabal file, so this command never needs to
-- discover anything.
runModuleCommand :: RuleSet -> Path Rel File -> [Text] -> ComponentKind -> IO Complaints
runModuleCommand rs file extensions component =
  runModuleLayer rs <$> factsForFile rs file extensions component

-- | One file's facts, with the file standing in for the module name. Used by
-- the module command and by the tests, so neither reaches around the extraction
-- path a real run uses.
factsForFile :: RuleSet -> Path Rel File -> [Text] -> ComponentKind -> IO ModuleContext
factsForFile rs file extensions component = do
  here <- resolveFile' (toFilePath file)
  src <- readSource here
  factsForSource rs file extensions component src

-- | The same, over source that is not on disk.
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
            -- The module command is given a file rather than a package, so
            -- there is no cabal file to say which component claims it.
            extractInputComponentName = ComponentName "lib",
            extractInputRules = rs
          }
  parseHaskellModule input >>= \case
    Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
    Right parsed -> pure (extractModuleContext extractInput parsed)

-- | Every rule that will run, and the ones turned off said as such: "quiet"
-- and "not asked" are what a reader of this list is telling apart.
--
-- Tab separated, so the columns line up for a reader and split for a script.
-- Colour and nothing else, no bold or faint: @safe-coloured-text@ emits those
-- whatever the terminal can do, where a colour disappears entirely when it
-- cannot, and a build log full of escape sequences is what this stream would
-- otherwise become.
listRules :: RuleSet -> [Chunk]
listRules rs =
  concat
    ( map (line False) (ruleSetRules rs)
        ++ map (line True) (ruleSetTurnedOff rs)
    )
  where
    line off r =
      [ fore blue (chunk (ruleIdText (ruleId r))),
        chunk "\t",
        if off then fore red (chunk "off") else chunk "runs",
        chunk "\t",
        chunk (levelText (ruleLevel r)),
        chunk "\t",
        chunk (classText (ruleClass r)),
        chunk "\t",
        chunk (guideRefFile (ruleGuide r)),
        chunk "\n"
      ]

-- | What there is to say about a name somebody asked to have explained.
--
-- Two constructors rather than one, because the two end in different places. An
-- explanation is what the command was asked for. A name nothing answers to is a
-- question this build cannot answer, and answering it with prose on the same
-- stream and the same exit code leaves a caller unable to tell the two apart.
data Explanation
  = Explained ![Chunk]
  | NoRuleCalled ![Chunk]
  deriving (Show, Eq)

-- | What a rule asks for and why, whether or not this run makes it.
--
-- A rule this repository has turned off can still be explained, and is said to
-- be off rather than said not to exist: it is in this build, so calling it
-- missing would send a reader looking for a typo they did not make.
explainRule :: RuleSet -> RuleId -> Explanation
explainRule rs rid = case ruleNamed rs rid of
  Nothing ->
    NoRuleCalled
      [ chunk "There is no rule called ",
        fore red (chunk (ruleIdText rid)),
        chunk " in this build of hopinion.\n",
        chunk "Run list-rules to see the ones there are.\n"
      ]
  Just r ->
    Explained
      ( concat
          [ [fore blue (chunk (ruleIdText (ruleId r))), chunk "\n"],
            [chunk (ruleText r), chunk "\n"],
            [chunk (ruleWhy r), chunk "\n"],
            [ fore cyan (chunk (T.concat ["From ", guideRefFile (ruleGuide r), ": ", guideRefSection (ruleGuide r)])),
              chunk "\n"
            ],
            [chunk (T.concat ["Class: ", classText (ruleClass r)]), chunk "\n"],
            turnedOff
          ]
      )
    where
      turnedOff :: [Chunk]
      turnedOff =
        [ fore red (chunk "This repository has turned it off, so this run does not make it.\n")
        | useOf rs rid == Just RuleTurnedOff
        ]

-- | A suppression in a file no component claims is watched by nobody, so it is
-- reported as something the tool could not judge rather than left to rot.
strayAnnotationsIn :: SourceRoot -> PackageModel -> IO [AnnotationProblem]
strayAnnotationsIn root pm = do
  files <- unclaimedSourceFiles pm
  concat <$> traverse problemIn [(rp, f) | f <- files, Just rp <- [relPathIn root f]]
  where
    problemIn (rp, file) = do
      contents <- readSource file
      pure
        [ AnnotationProblem
            { annotationProblemSpan = wholeFileSpan rp,
              annotationProblemMessage =
                "This file is in no cabal component, so no suppression in it is ever judged. \
                \Add the module to its component, or delete the file."
            }
        | T.isInfixOf "[allow:" contents
        ]

-- | One level's verdict: what its rules found, with its own suppressions given
-- the chance to answer for it.
--
-- The two layers differ only in what they run over and where their suppressions
-- live, so this is built once here.
layerComplaints :: RuleSet -> Level -> CheckResult -> [AnnotationFact] -> Complaints
layerComplaints rs level result inScope =
  let sup = applySuppression (annotationsAtLevel rs level inScope) (checkResultFindings result)
   in complaintsOf
        ( concat
            [ map ComplaintFinding (suppressionRemaining sup),
              map ComplaintUnused (suppressionUnused sup),
              map ComplaintOverBroad (suppressionOverBroad sup)
            ]
        )

-- | Each level judges exactly the annotations naming its own rules, which keeps
-- unused-annotation detection sound without a global pass.
annotationsAtLevel :: RuleSet -> Level -> [AnnotationFact] -> [AnnotationFact]
annotationsAtLevel rs l =
  filter ((== Just l) . fmap ruleLevel . ruleFor rs . annotationFactRule)
