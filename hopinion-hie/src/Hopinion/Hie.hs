{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the compiler wrote down about a module, read out of its @.hie@ file.
--
-- Its own package because @.hie@ is read by the @ghc@ library at the version
-- that wrote it, and hopinion parses with @ghc-lib-parser@. Both expose modules
-- under @GHC.@, so one component cannot import both. Nothing but plain data
-- crosses the boundary, so the rest of the tool never learns which of the two
-- is on the other side.
--
-- The version coupling this leaves is real and contained: the reader has to be
-- built by the compiler that built the code under check. The Nix layer takes
-- both from one package set, which is what makes them agree by construction.
module Hopinion.Hie
  ( CompiledModule (..),
    readCompiledModule,
  )
where

import Control.Exception (SomeException, displayException, evaluate, try)
import qualified Data.Map as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import GHC.Iface.Ext.Binary (hie_file_result, readHieFile)
import GHC.Iface.Ext.Types
  ( HieAST (..),
    HieFile (..),
    NodeInfo (..),
    getAsts,
    getSourcedNodeInfo,
    hie_asts,
  )
import GHC.Types.Name (nameOccName)
import GHC.Types.Name.Cache (initNameCache)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Unit.Module (moduleName, moduleNameString)

-- | One module as the compiler saw it.
--
-- Names and not declarations, because a @.hie@ file keeps no shape for
-- generated code: a splice's whole expansion arrives as one leaf node carrying
-- the union of every annotation and every name it produced, so which class went
-- with which type is not recoverable from it. What a name set does answer, and
-- answer soundly, is the negative: a name occurring nowhere in the compiled
-- module was generated nowhere in it either.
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
    compiledModuleNames :: !(Set Text)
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
    let compiled =
          CompiledModule
            { compiledModuleName = T.pack (moduleNameString (moduleName (hie_module file))),
              compiledModuleFile = hie_hs_file file,
              compiledModuleNames = S.unions (map namesOf (M.elems (getAsts (hie_asts file))))
            }
    -- Forced here so that a file this compiler cannot read fails inside the
    -- catch rather than later, where the answer would be an exception in the
    -- middle of a run instead of a rule knowing nothing.
    _ <- evaluate (S.size (compiledModuleNames compiled))
    pure compiled
  pure $ case result of
    Left (e :: SomeException) -> Left (T.pack (displayException e))
    Right compiled -> Right compiled

namesOf :: HieAST a -> Set Text
namesOf ast =
  S.unions
    ( [ S.fromList
          [ T.pack (occNameString (nameOccName n))
          | Right n <- M.keys (nodeIdentifiers info)
          ]
      | info <- M.elems (getSourcedNodeInfo (sourcedNodeInfo ast))
      ]
        ++ map namesOf (nodeChildren ast)
    )
