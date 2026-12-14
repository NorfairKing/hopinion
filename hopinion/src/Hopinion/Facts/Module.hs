{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Facts.Module
  ( ModuleContext (..),
    ModuleRole (..),
    ModuleSyntax (..),
    moduleContextOutcome,
    moduleContextRef,
    scopeOf,
    moduleContextIsSpecFile,
    isSpecFilePath,
  )
where

import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Comment (CommentFact (..))
import Hopinion.Facts.Component
import Hopinion.Facts.Decl
import Hopinion.Facts.Instance
import Hopinion.Facts.Name
import Hopinion.Facts.Outcome
import Hopinion.Facts.Package (PackageRole)
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression
import Hopinion.Nodes (Nodes)
import Hopinion.Parse (ParsedModule)
import Path (File, Path, Rel, filename)

-- | Everything the parser saw about one module.
--
-- Never serialised, and that is the point: a rule that reads one runs in the
-- process that produced it, so a fact it turns straight into a finding is never
-- written down. What a rule does have to carry, that rule says.
--
-- The facts here are the ones more than one part of the tool reads.
-- A fact only one rule reads is that rule's to extract from the parse tree in
-- 'moduleContextSyntax', so that a rule, shipped or not, never needs a field
-- added here.
data ModuleContext = ModuleContext
  { moduleContextModule :: !ModuleKey,
    moduleContextPath :: !(Path Rel File),
    moduleContextComponent :: !ComponentKind,
    -- | Which component, by name, so that two modules GHC both calls Main are
    -- two modules here as well.
    moduleContextComponentName :: !ComponentName,
    -- | Whether the module is in a package that holds what tests share, rather
    -- than in one that makes a program.
    moduleContextPackageRole :: !PackageRole,
    -- | Whether this is the component's entry point, which neither the name nor
    -- the file says when the component passes @-main-is@.
    moduleContextRole :: !ModuleRole,
    -- | Every top-level declaration, in source order.
    moduleContextDecls :: ![DeclFact],
    -- | Every import, in source order.
    moduleContextImports :: ![ImportSite],
    moduleContextInstances :: ![InstanceFact],
    moduleContextComments :: ![CommentFact],
    moduleContextAnnotations :: ![AnnotationFact],
    moduleContextAnnotationProblems :: ![AnnotationProblem],
    moduleContextSyntax :: !ModuleSyntax
  }

-- | Whether a module is the one a component's @main-is@ names, and if so, the
-- function its program starts in.
--
-- That module is usually @Main@ and that function usually @main@, but
-- @-main-is@ can make them anything.
data ModuleRole
  = ModuleRoleEntryPoint !DeclName
  | ModuleRoleOther

-- | What reading the module's source came to, with the parse itself when there
-- was one.
--
-- The parse travels with the facts so that the module is parsed once however
-- many rules read it.
-- So do the nodes the rules of the run asked for, so that it is walked once
-- too, whichever level the rules that asked are at.
data ModuleSyntax
  = ModuleSyntaxParsed !ParsedModule !Nodes
  | ModuleSyntaxFailed !Position !Text
  | -- | The module is real and its source is not Haskell: a preprocessor
    -- generates it at build time.
    ModuleSyntaxNotHaskellSource

-- | What reading the module came to, as it is written down for the layers that
-- never see the parse.
moduleContextOutcome :: ModuleContext -> ParseOutcome
moduleContextOutcome ctx = case moduleContextSyntax ctx of
  ModuleSyntaxParsed _ _ -> ParseOutcomeOk
  ModuleSyntaxFailed pos msg -> ParseOutcomeFailed pos msg
  ModuleSyntaxNotHaskellSource -> ParseOutcomeNotHaskellSource

-- | Which module this is, in which component, which is what a scope names.
moduleContextRef :: ModuleContext -> ModuleRef
moduleContextRef ctx =
  ModuleRef
    { moduleRefComponent = moduleContextComponentName ctx,
      moduleRefModule = moduleContextModule ctx
    }

-- | The scope a span falls inside, which is where an annotation about
-- something written there has to go: the import or the declaration it is in,
-- and otherwise the whole file.
--
-- Whole lines rather than columns, because a suppression is written above a
-- line and an import or a declaration is what a reader would put it above.
--
-- An import is outside every declaration, so it is looked for on its own.
-- Comment attachment places a suppression written directly above an import in
-- that import's scope too, which is what lets the one reach a finding on the
-- other, for every rule, without reaching the rest of the file.
scopeOf :: ModuleContext -> Span -> ScopeKey
scopeOf ctx sp =
  let ref = moduleContextRef ctx
      line = positionLine (spanStart sp)
      spansLine :: Span -> Bool
      spansLine s = positionLine (spanStart s) <= line && line <= positionLine (spanEnd s)
   in case [i | i <- moduleContextImports ctx, spansLine (importSiteSpan i)] of
        (i : _) -> ScopeKeyOfImport ref (importSiteModule i)
        [] -> case [d | d <- moduleContextDecls ctx, spansLine (declFactSpan d)] of
          (d : _) -> ScopeKeyOfDecl ref (declFactName d)
          [] -> ScopeKeyOfFile ref

-- | Whether this module is a test file, which is what the rules about test
-- files are asking about.
--
-- The file name is the whole of it, and it is the convention sydtest and every
-- discovery mechanism over it already run on: the tests for a module are in a
-- file named after that module with @Spec@ on the end. Read here rather than in
-- each rule, so that what a test file is has one answer.
moduleContextIsSpecFile :: ModuleContext -> Bool
moduleContextIsSpecFile = isSpecFilePath . moduleContextPath

-- | The file name alone, so that what a test file is can be asked of a path.
--
-- A file named exactly @Spec.hs@ is not one, even though @Spec@ is on the end
-- of it. That is the entry point discovery generates from, and a preprocessor
-- writes its module header, so a rule reading the source for an export list or
-- for what the file binds is reading a file that has neither and cannot be
-- given either.
isSpecFilePath :: Path Rel File -> Bool
isSpecFilePath path =
  let name = relPathText (filename path)
   in T.isSuffixOf "Spec.hs" name && name /= "Spec.hs"
