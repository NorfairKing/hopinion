{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | One spec for every rule, so that adding a rule adds resources and no test
-- code, and one test for every resource, so that adding a case adds a file and
-- no test code either. It also carries the meta-properties, which therefore
-- cost nothing per rule.
module Hopinion.RuleSpec (spec) where

import Control.Monad (unless)
import Data.List (isPrefixOf, nub, sort, sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hopinion.Facts
import Hopinion.Project
import Hopinion.Report
import Hopinion.Report.Render
import Hopinion.Rule
import Hopinion.Rule.Gen (shippedRules)
import Hopinion.Rule.Id
import Hopinion.Rule.Registry (builtinRuleSet)
import Hopinion.Run
import Path (parseRelFile, toFilePath)
import Path.IO (resolveDir')
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess)
import Test.Syd

-- | A directory per rule, named after it, holding the code that rule must and
-- must not report on. The name is a plain one now that ids are PascalCase with
-- nothing in them a directory name cannot hold.
resourceDir :: FilePath
resourceDir = "test_resources/Rule"

-- | What a resource in a rule's directory is for: code the rule must stay quiet
-- about, or code it must report on. A name that says neither is an error, so
-- nothing can sit in a rule's directory without a test over it.
data ResourceCase
  = CleanCase
  | DirtyCase
  deriving stock (Show, Eq, Ord)

caseOf :: FilePath -> Maybe ResourceCase
caseOf name
  | "good" `isPrefixOf` name = Just CleanCase
  | "bad" `isPrefixOf` name = Just DirtyCase
  | otherwise = Nothing

-- | Whether this rule's level makes the layered path meaningful over the same
-- resources.
data SplitCheck
  = SplitIsUnderTest
  | SplitIsNotUnderTest

spec :: Spec
spec = do
  -- What the closed enum used to guarantee at compile time. Two rules by one
  -- name, or a name that is not an id, is now a value that fails to be a set,
  -- and this is where the rules that ship are held to being one.
  it "ships rules that are a set" $
    case builtinRuleSet of
      Right _ -> pure ()
      Left err -> expectationFailure (T.unpack err)

  -- Both directions at once: a rule with no resources fails here, and so does a
  -- directory left behind by a renamed or deleted rule.
  it "has one resource directory per rule and no others" $ do
    entries <- listDirectory resourceDir
    sort entries `shouldBe` sort (map (T.unpack . ruleIdText . ruleId) (ruleSetRules shippedRules))

  -- An id is what a suppression names, so it has to survive being written down
  -- and read back. Both directions, since a rule whose text no longer parses
  -- would take every suppression naming it with it.
  it "reads every rule id back from the text it is written as" $
    traverse (parseRuleId . ruleIdText . ruleId) (ruleSetRules shippedRules)
      `shouldBe` Just (map ruleId (ruleSetRules shippedRules))

  mapM_ ruleSpec (ruleSetRules shippedRules)

ruleSpec :: Rule -> Spec
ruleSpec r =
  describe (T.unpack (ruleIdText rid)) $ do
    let dir = resourceDir </> T.unpack (ruleIdText rid)

    -- A rule with only clean resources would pass while never firing, and a
    -- rule with only dirty ones would pass while firing on everything, so both
    -- have to be there. Written as one assertion over the whole listing, so a
    -- resource named for neither fails here rather than sitting unread.
    it "has a clean case and a dirty one, and nothing else" $ do
      entries <- listDirectory dir
      sort (nub (map caseOf entries)) `shouldBe` [Just CleanCase, Just DirtyCase]

    case ruleLevel r of
      LevelModule -> scenarioDir dir (moduleScenario rid)
      LevelPackage -> projectScenarios rid dir SplitIsNotUnderTest
      LevelProject -> projectScenarios rid dir SplitIsUnderTest
  where
    rid = ruleId r

-- | One module, and beside it the golden of what the rule makes of it.
--
-- The golden rather than only its emptiness, because "reports something" is
-- satisfied by a rule that reports the wrong line, about the wrong declaration,
-- with the wrong sentence in it. Those are the ways a rule is wrong that a
-- count cannot see, and the suppression a reader is offered is built out of two
-- of them.
moduleScenario :: RuleId -> FilePath -> Spec
moduleScenario rid path
  | takeExtension path /= ".hs" =
      it "is a golden belonging to a case beside it" $ do
        takeExtension path `shouldBe` ".golden"
        caseOf (takeFileName path) `shouldNotBe` Nothing
  | otherwise = do
      relFile <- runIO (parseRelFile path)

      it "reports what the golden says" $
        goldenTextFile (path ++ ".golden") (renderFindings <$> findingsInModule rid path)

      case caseOf (takeFileName path) of
        Just CleanCase ->
          it "reports nothing" $ do
            fs <- findingsInModule rid path
            fs `shouldBe` []
        Just DirtyCase ->
          it "reports something" $ do
            fs <- findingsInModule rid path
            fs `shouldNotBe` []
        Nothing ->
          it
            "is named for what it is a case of"
            (expectationFailure (unwords ["Neither a good nor a bad case:", path]) :: IO ())

      -- A rule reads structure, so reformatting the code must not change what it
      -- says about it. The spans move and the messages do not, so the messages
      -- are what is compared.
      unless (takeFileName path `elem` formatSensitive) $
        it "says the same thing after ormolu" $ do
          before' <- map findingMessage <$> findingsInModule rid path
          original <- TIO.readFile path
          formatted <- T.pack <$> readProcess "ormolu" ["--stdin-input-file", path] (T.unpack original)
          facts <- factsForSource (ruleNamesOf shippedRules) (RelPath relFile) [] ComponentLib formatted
          let after' =
                [ findingMessage f
                | f <- complaintsFindings (runReportComplaints (runModuleLayer shippedRules facts)),
                  findingRule f == rid
                ]
          after' `shouldBe` before'

-- | Resources whose layout is the thing under test, so ormolu would be
-- rewriting the case rather than reformatting it. Empty, and kept because the
-- comment rules that are coming are the ones that will need it.
formatSensitive :: [FilePath]
formatSensitive = []

-- | A rule above the module level needs a whole repository per case rather than
-- a module, and @scenarioDir@ enumerates files, so the enumeration is here.
projectScenarios :: RuleId -> FilePath -> SplitCheck -> Spec
projectScenarios rid dir splitCheck = do
  entries <- runIO (subdirectoriesOf dir)
  mapM_ (projectScenario rid dir splitCheck) entries

projectScenario :: RuleId -> FilePath -> SplitCheck -> FilePath -> Spec
projectScenario rid dir splitCheck entry =
  describe entry $ do
    let project = dir </> entry

    it "reports what the golden says" $
      goldenTextFile (project ++ ".golden") (renderFindings <$> findingsInProject rid project)

    case caseOf entry of
      Just CleanCase ->
        it "reports nothing" $ do
          fs <- findingsInProject rid project
          fs `shouldBe` []
      Just DirtyCase ->
        it "reports something" $ do
          fs <- findingsInProject rid project
          fs `shouldNotBe` []
      Nothing ->
        it
          "is named for what it is a case of"
          (expectationFailure (unwords ["Neither a good nor a bad case:", project]) :: IO ())

    case splitCheck of
      SplitIsNotUnderTest -> pure ()
      SplitIsUnderTest ->
        it "reports the same through fact files as in one process" (splitAgrees project)

-- | The scenarios, which are the directories: a rule above the module level is
-- given a repository per case, and the goldens beside them are files.
--
-- Empty rather than an exception when the directory is absent, so that a rule
-- whose resources are missing fails the listing test above with a message
-- rather than taking the whole suite down at definition time.
subdirectoriesOf :: FilePath -> IO [FilePath]
subdirectoriesOf dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      entries <- sort <$> listDirectory dir
      filterDirectories entries
  where
    filterDirectories [] = pure []
    filterDirectories (e : es) = do
      isDir <- doesDirectoryExist (dir </> e)
      rest <- filterDirectories es
      pure (if isDir then e : rest else rest)

-- | Every finding as one line: which rule, where, what it is about, and what it
-- says.
--
-- What it is about is in there because the scope is what a suppression is
-- matched on, so a rule that points at the right line and names the wrong
-- declaration is a rule whose suppression cannot be written. Sorted, because
-- the order findings arrive in is the order a query returned them and nothing
-- about the rule.
renderFindings :: [Finding] -> Text
renderFindings fs =
  T.unlines
    ( sort
        [ T.intercalate
            "\t"
            [ ruleIdText (findingRule f),
              spanText (findingSpan f),
              scopeText (findingScope f),
              findingMessage f
            ]
        | f <- fs
        ]
    )
  where
    scopeText sk = case sk of
      ScopeOfFile m -> moduleRefText m
      ScopeOfDecl m d -> T.concat [moduleRefText m, " ", declNameText d]

findingsInModule :: RuleId -> FilePath -> IO [Finding]
findingsInModule rid path = do
  relFile <- parseRelFile path
  report <- runModuleCommand shippedRules relFile [] ComponentLib
  pure [f | f <- complaintsFindings (runReportComplaints report), findingRule f == rid]

findingsInProject :: RuleId -> FilePath -> IO [Finding]
findingsInProject rid dir = do
  report <- runCheck shippedRules noHieDirectories =<< rootAt dir
  complaintsFailures (runReportComplaints report) `shouldBe` []
  pure [f | f <- complaintsFindings (runReportComplaints report), findingRule f == rid]

-- | The property that keeps the split honest: running a project rule through
-- fact files on disk must find exactly what running it in one process finds.
--
-- This is what catches the whole class of bug the split introduces, where a
-- project rule reads a fact that is sitting in memory in the all-in-one path
-- and that extraction never serialises. It runs per project rule rather than
-- over a list of projects, so a rule added later is covered without anyone
-- remembering to add it anywhere.
splitAgrees :: FilePath -> IO ()
splitAgrees dir = withSystemTempDirectory "hopinion-split" $ \tmp -> do
  root <- rootAt dir
  inOneProcess <- runCheck shippedRules noHieDirectories root
  eModels <- discoverPackages root (sourceRootDir root)
  case eModels of
    Left err -> expectationFailure (T.unpack err)
    Right models -> do
      names <- mapM (writeOne tmp root) models
      throughFiles <- runProjectCommand shippedRules noHieDirectories [tmp </> T.unpack n | n <- names] names Nothing
      complaintsFailures (runReportComplaints throughFiles) `shouldBe` []
      -- Every finding, not only the project ones: the project phase unions in
      -- what the package phase already found, so the two paths agree or they
      -- do not.
      sortedFindings throughFiles `shouldBe` sortedFindings inOneProcess

-- | What the package command writes, written the same way, so that the layered
-- path under test is the one the derivations run.
writeOne :: FilePath -> SourceRoot -> PackageModel -> IO T.Text
writeOne tmp root pm = do
  let name = packageNameText (packageModelName pm)
  let dir = tmp </> T.unpack name
  createDirectoryIfMissing True dir
  absDir <- resolveDir' (toFilePath (packageModelDir pm))
  report <- runPackageCommand shippedRules noHieDirectories root absDir (Just dir)
  (sources, _) <- sourcesForReport [root] report
  writeReportTo shippedRules dir sources report
  pure name

sortedFindings :: RunReport -> [Finding]
sortedFindings report =
  sortOn
    (\f -> (findingSpan f, ruleIdText (findingRule f), findingMessage f))
    (complaintsFindings (runReportComplaints report))

-- | A source root over a directory, resolved against the working directory the
-- suite runs in, which is the package directory.
rootAt :: FilePath -> IO SourceRoot
rootAt dir = do
  absDir <- resolveDir' dir
  pure SourceRoot {sourceRootDir = absDir, sourceRootPrefix = Nothing}
