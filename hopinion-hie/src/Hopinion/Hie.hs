{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the compiler wrote down about a module, read out of what it left
-- behind: the @.hie@ file for what the module names, and the @.hi@ interface
-- for what it declares.
--
-- Its own package because both are read by the @ghc@ library at the version
-- that wrote them, and hopinion parses with @ghc-lib-parser@. Both expose
-- modules under @GHC.@, so one component cannot import both. Nothing but plain
-- data crosses the boundary, so the rest of the tool never learns which of the
-- two is on the other side.
--
-- The version coupling this leaves is real and contained: the reader has to be
-- built by the compiler that built the code under check. The Nix layer takes
-- both from one package set, which is what makes them agree by construction.
module Hopinion.Hie
  ( CompiledModule (..),
    readCompiledModule,
    DeclaredInstance (..),
    readDeclaredInstances,
  )
where

import Control.Exception (SomeException, displayException, evaluate, try)
import qualified Data.Map as M
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import GHC.Iface.Binary (CheckHiWay (..), TraceBinIFace (..), readBinIface)
import GHC.Iface.Ext.Binary (hie_file_result, readHieFile)
import GHC.Iface.Ext.Types
  ( HieAST (..),
    HieFile (..),
    NodeInfo (..),
    getAsts,
    getSourcedNodeInfo,
    hie_asts,
  )
import GHC.Iface.Syntax (IfaceClsInst (..))
import GHC.Iface.Type (IfaceTyCon (..))
import GHC.Platform (genericPlatform)
import GHC.Platform.Profile (Profile (..))
import GHC.Types.Name (nameOccName)
import GHC.Types.Name.Cache (initNameCache)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Unit.Module.ModIface (mi_insts)

-- | What one module's @.hie@ file is worth to a rule.
--
-- Which is what its generated code named, and nothing else. A @.hie@ file keeps
-- no shape for generated code: a splice's whole expansion arrives as one leaf
-- node carrying the union of every name it produced, so which class went with
-- which type is not recoverable from it, and what a module declares is read
-- from its interface instead.
--
-- The names of a module's ordinary code are not carried, because nothing asks:
-- what the parser read is what the rules read it from. Building the union of
-- them cost a second walk of the whole tree and a set per module, for an
-- answer the interface gives exactly.
--
-- This is the seam where more of the file arrives. A @.hie@ file also holds the
-- type of every node and the span of every occurrence, which is what the rules
-- that no parser can reach will need. Nothing reads those yet, so nothing
-- carries them yet.
data CompiledModule = CompiledModule
  { compiledModuleName :: !Text,
    -- | The source file GHC compiled, as GHC was given it. Not a repository
    -- path: a build sees one package at a time, so this is relative to that
    -- package. It is here because a module name does not identify a module.
    -- Every component with a @main-is@ has one called @Main@, and two of them
    -- are told apart by the file they came from and by nothing else.
    compiledModuleFile :: !FilePath,
    -- | One set per splice expansion: see 'generatedOf'.
    compiledModuleGenerated :: ![Set Text]
  }
  deriving (Show, Eq, Generic)

instance Validity CompiledModule

-- | Read one @.hie@ file, or say why it could not be read.
--
-- A file written by another compiler is the expected failure, and it is
-- reported rather than thrown: the caller's answer to it is to know nothing
-- about the module, which is what it knows with no file at all.
readCompiledModule :: FilePath -> IO (Either Text CompiledModule)
readCompiledModule path = do
  result <- try $ do
    cache <- initNameCache 'z' []
    file <- hie_file_result <$> readHieFile cache path
    let asts = M.elems (getAsts (hie_asts file))
    let compiled =
          CompiledModule
            { compiledModuleName = T.pack (moduleNameString (moduleName (hie_module file))),
              compiledModuleFile = hie_hs_file file,
              compiledModuleGenerated = concatMap generatedOf asts
            }
    -- Forced here so that a file this compiler cannot read fails inside the
    -- catch rather than later, where the answer would be an exception in the
    -- middle of a run instead of a rule knowing nothing.
    _ <- evaluate (length (compiledModuleGenerated compiled))
    pure compiled
  pure $ case result of
    Left (e :: SomeException) -> Left (reason e)
    Right compiled -> Right compiled

-- | Why a file could not be read, in the one line that says it.
--
-- The rest of what an exception carries here is a backtrace through this
-- reader, which is of no use to the person the reason is shown to: they are
-- being told that a file a build wrote cannot be read, and what they can act on
-- is which file and what was wrong with it.
reason :: SomeException -> Text
reason = T.takeWhile (/= '\n') . T.pack . displayException

namesAt :: HieAST a -> Set Text
namesAt ast =
  S.fromList
    [ T.pack (occNameString (nameOccName n))
    | info <- M.elems (getSourcedNodeInfo (sourcedNodeInfo ast)),
      Right n <- M.keys (nodeIdentifiers info)
    ]

-- | The name sets of the nodes that name more than one thing at once.
--
-- Generated code arrives as one node carrying the union of every name it
-- produced, where ordinary code spreads its names across a leaf each. So a node
-- naming two things is what an expansion looks like from here, and it is the
-- only place two names can be known to have arrived together.
--
-- Not only childless nodes, which is what this asked for first and which was
-- measured wrong: a declaration splice does collapse to a leaf, and an
-- expression splice keeps children. Asking for leaves therefore found every
-- generated instance and no generated call at all, which is the half the met
-- side needs. Ordinary code produces no such node in the fixture that measures
-- this.
--
-- That togetherness is the whole point. Whether a test suite generated
-- @genValidSpec \@T@ cannot be answered by a module-wide name set, which says
-- only that both names occur somewhere; it can be answered by asking whether
-- any one expansion names both.
generatedOf :: HieAST a -> [Set Text]
generatedOf ast =
  [names | let { names = namesAt ast }, S.size names > 1] ++ concatMap generatedOf (nodeChildren ast)

-- | One instance a module declares, however it came to declare it.
--
-- The class and the type as the compiler resolved them, which is what makes
-- this answer the question a splice makes unanswerable from source: an
-- interface records the instances a module defines whether they were written,
-- derived, or generated by Template Haskell, and it records them the same way.
--
-- The type is the head's constructor and nothing else. @instance GenValid
-- (Set Int)@ is an instance for @Set@, which is the same lossiness the source
-- side already has and for the same reason: obligations.md wants "is this type
-- tested" rather than "is this instantiation tested".
data DeclaredInstance = DeclaredInstance
  { declaredInstanceClass :: !Text,
    declaredInstanceType :: !Text
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity DeclaredInstance

-- | Every instance one module declares, read out of its @.hi@ interface, or why
-- it could not be read.
--
-- A generic platform and no ways, because nothing here looks at either: they
-- exist to name the flavour of a build, and this only ever reads the instance
-- list. The way tag is ignored for the same reason, so that a profiled or
-- threaded build's interface reads the same as any other.
readDeclaredInstances :: FilePath -> IO (Either Text [DeclaredInstance])
readDeclaredInstances path = do
  result <- try $ do
    cache <- initNameCache 'z' []
    iface <- readBinIface profile cache IgnoreHiWay QuietBinIFace path
    let instances = mapMaybe declaredInstanceOf (mi_insts iface)
    -- Forced inside the catch for the same reason the .hie read is: a file this
    -- compiler cannot read must fail here, where the answer is "nothing known",
    -- rather than later in the middle of a rule.
    _ <- evaluate (length instances)
    pure instances
  pure $ case result of
    Left (e :: SomeException) -> Left (reason e)
    Right instances -> Right instances
  where
    profile = Profile {profilePlatform = genericPlatform, profileWays = mempty}

-- | An instance whose head is not a type constructor is not one an obligation
-- can be about, since there is no type to write @genValidSpec \@T@ at.
--
-- The last of the head types rather than the first, because the first can be a
-- kind: an interface records the invisible arguments too, and a class whose
-- parameter is poly-kinded has its kind in front. Measured, not read from the
-- manual: a poly-kinded class applied to a type arrives as @[TYPE, Widget]@ and
-- an ordinary one as @[Written]@. The obligation rules are all about
-- single-parameter classes, where the last is the one that was written.
declaredInstanceOf :: IfaceClsInst -> Maybe DeclaredInstance
declaredInstanceOf inst = case reverse (ifInstTys inst) of
  (Just tycon : _) ->
    Just
      DeclaredInstance
        { declaredInstanceClass = T.pack (occNameString (nameOccName (ifInstCls inst))),
          declaredInstanceType = T.pack (occNameString (nameOccName (ifaceTyConName tycon)))
        }
  _ -> Nothing
