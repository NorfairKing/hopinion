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

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import qualified Data.Set as S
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

-- | The whole project in one process, which is the only way to run so far.
runCheck :: RuleSet -> SourceRoot -> IO RunReport
runCheck rs root = withPackages root $ \models -> do
  contexts <- readModules rs (concatMap packageModelComponents models)
  pure (foldMap (runModuleLayer rs) contexts)

withPackages :: SourceRoot -> ([PackageModel] -> IO RunReport) -> IO RunReport
withPackages root act = do
  eModels <- discoverPackages root (sourceRootDir root)
  case eModels of
    Left err -> pure (failedReport [renderDiscoveryError err])
    Right models -> act models

-- | Every module of every component, read in parallel.
--
-- Reading is the whole cost of a run and modules do not depend on each other,
-- so this is the one place worth spending cores on.
--
-- One chunk per capability rather than one thread per module, which would put a
-- parse per module in flight and make a run's residency the repository's.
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

-- | What every rule makes of one module.
--
-- A module the rules cannot run over is not one they know nothing about. A
-- module that did not parse is a failure of the run; one whose source is a
-- preprocessor's input holds no Haskell, and 'runStatsUnread' is what keeps its
-- silence from reading as compliance.
runModuleLayer :: RuleSet -> ModuleContext -> RunReport
runModuleLayer rs mf =
  RunReport
    { runReportComplaints =
        complaintsOf
          ( map ComplaintFinding (checkResultFindings (resultFor (moduleContextOutcome mf)))
              ++ map ComplaintFailure (failures (moduleContextOutcome mf))
          ),
      runReportStats =
        RunStats
          { runStatsUnread = unread (moduleContextOutcome mf),
            runStatsRulesRun = S.fromList (map ruleId (ruleSetRules rs))
          }
    }
  where
    resultFor = \case
      ParsedOk -> foldMap (\c -> c mf) [moduleCheckFindings (ruleCheck r) | r <- ruleSetRules rs]
      ParseFailed _ _ -> noResult
      NotHaskellSource -> noResult

    failures = \case
      ParseFailed pos msg ->
        [ T.concat
            [ relPathText (moduleContextPath mf),
              ":",
              T.pack (show (positionLine pos)),
              ":",
              T.pack (show (positionCol pos)),
              ": ",
              msg
            ]
        ]
      _ -> []

    unread = \case
      NotHaskellSource -> [moduleContextPath mf]
      _ -> []

-- | One module, for an editor or for debugging the parser. The context comes
-- from flags rather than from a cabal file, so this command never needs to
-- discover anything.
runModuleCommand :: RuleSet -> Path Rel File -> [Text] -> ComponentKind -> IO RunReport
runModuleCommand rs file extensions component =
  runModuleLayer rs <$> factsForFile file extensions component

-- | One file's facts, with the file standing in for the module name. Used by
-- the module command and by the tests, so neither reaches around the extraction
-- path a real run uses.
factsForFile :: Path Rel File -> [Text] -> ComponentKind -> IO ModuleContext
factsForFile file extensions component = do
  src <- readSource (toFilePath file)
  factsForSource (RelPath file) extensions component src

-- | The same, over source that is not on disk.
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

-- | Every rule that will run, and the ones turned off said as such: "quiet"
-- and "not asked" are what a reader of this list is telling apart.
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
          classText (ruleClass r),
          guideRefFile (ruleGuide r)
        ]

-- | What there is to say about a name somebody asked to have explained.
--
-- Two constructors rather than one 'Text', because the two end in different
-- places. An explanation is what the command was asked for. A name nothing
-- answers to is a question this build cannot answer, and answering it with
-- prose on the same stream and the same exit code leaves a caller unable to
-- tell the two apart.
data Explanation
  = Explained !Text
  | NoRuleCalled !Text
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
      ( T.unlines
          [ T.concat ["There is no rule called ", ruleIdText rid, " in this build of hopinion."],
            "Run list-rules to see the ones there are."
          ]
      )
  Just r ->
    Explained
      ( T.unlines
          ( [ ruleIdText (ruleId r),
              ruleText r,
              ruleWhy r,
              T.concat
                [ "From ",
                  guideRefFile (ruleGuide r),
                  ": ",
                  guideRefSection (ruleGuide r)
                ],
              T.concat ["Class: ", classText (ruleClass r)]
            ]
              ++ turnedOff
          )
      )
    where
      turnedOff :: [Text]
      turnedOff =
        [ "This repository has turned it off, so this run does not make it."
        | useOf rs rid == Just RuleTurnedOff
        ]
