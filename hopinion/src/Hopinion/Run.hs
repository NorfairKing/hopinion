{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The commands, over everything else.
--
-- Every command takes the rule set it runs rather than reading one this module
-- knows, which is what lets a repository add rules of its own.
module Hopinion.Run
  ( runCheck,
    runModuleCommand,
    factsForFile,
    factsForSource,
    runModuleLayer,
    listRules,
    Explanation (..),
    explainRule,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Extract
import Hopinion.Facts
import Hopinion.Parse
import Hopinion.Project
import Hopinion.Report
import Hopinion.Rule
import Hopinion.Rule.Id
import Path (File, Path, Rel, toFilePath)
import Path.IO (resolveFile')
import Text.Colour (Chunk, blue, chunk, cyan, fore, red)
import UnliftIO.Async (pooledMapConcurrently)

-- | The whole project in one process, which is the only way to run so far.
runCheck :: RuleSet -> SourceRoot -> IO Complaints
runCheck rs root = withPackages root $ \models -> do
  contexts <- readModules (concatMap packageModelComponents models)
  pure (foldMap (runModuleLayer rs) contexts)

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
readModules :: [ComponentModel] -> IO [ModuleContext]
readModules components =
  pooledMapConcurrently
    (uncurry moduleContextFor)
    [(cm, mm) | cm <- components, mm <- componentModelModules cm]

moduleContextFor :: ComponentModel -> ModuleModel -> IO ModuleContext
moduleContextFor cm mm = do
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
  complaintsOf
    ( map ComplaintFinding (checkResultFindings (resultFor (moduleContextOutcome mf)))
        ++ map ComplaintFailure (failures (moduleContextOutcome mf))
    )
  where
    resultFor = \case
      ParsedOk -> foldMap (\c -> c mf) [moduleCheckFindings (ruleCheck r) | r <- ruleSetRules rs]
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
  runModuleLayer rs <$> factsForFile file extensions component

-- | One file's facts, with the file standing in for the module name. Used by
-- the module command and by the tests, so neither reaches around the extraction
-- path a real run uses.
factsForFile :: Path Rel File -> [Text] -> ComponentKind -> IO ModuleContext
factsForFile file extensions component = do
  here <- resolveFile' (toFilePath file)
  src <- readSource here
  factsForSource file extensions component src

-- | The same, over source that is not on disk.
factsForSource :: Path Rel File -> [Text] -> ComponentKind -> Text -> IO ModuleContext
factsForSource rp extensions component src = do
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
            extractInputComponentName = ComponentName "lib"
          }
  parseHaskellModule input >>= \case
    Left (errLoc, msg) -> pure (failedModuleContext extractInput errLoc msg)
    Right parsed -> pure (extractModuleContext extractInput parsed)

-- | Every rule this build has.
--
-- Tab separated, so the columns line up for a reader and split for a script.
-- Colour and nothing else, no bold or faint: @safe-coloured-text@ emits those
-- whatever the terminal can do, where a colour disappears entirely when it
-- cannot, and a build log full of escape sequences is what this stream would
-- otherwise become.
listRules :: RuleSet -> [Chunk]
listRules rs = concatMap line (ruleSetRules rs)
  where
    line r =
      [ fore blue (chunk (ruleIdText (ruleId r))),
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

-- | What a rule asks for and why.
explainRule :: RuleSet -> RuleId -> Explanation
explainRule rs rid = case ruleFor rs rid of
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
            [chunk (T.concat ["Class: ", classText (ruleClass r)]), chunk "\n"]
          ]
      )
