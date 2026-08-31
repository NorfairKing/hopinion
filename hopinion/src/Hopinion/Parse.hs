{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Extension resolution and the parse of a module's text.
--
-- Declarations and instances come from the parse tree, which is the only place
-- they exist.
module Hopinion.Parse
  ( ParseInput (..),
    ParsedModule (..),
    parseHaskellModule,
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Driver.Session
  ( DynFlags,
    defaultDynFlags,
    xopt,
    xopt_set,
    xopt_unset,
  )
import GHC.Hs (GhcPs, HsModule)
import qualified GHC.LanguageExtensions as LangExt
import GHC.Parser.Lexer (PState (..), ParseResult (..))
import GHC.Types.SrcLoc (Located)
import qualified GHC.Types.SrcLoc as SrcLoc
import Hopinion.Facts
import qualified Language.Haskell.GhclibParserEx.GHC.Driver.Session as ExSession
import qualified Language.Haskell.GhclibParserEx.GHC.Parser as ExParser
import Language.Haskell.GhclibParserEx.GHC.Settings.Config (fakeSettings)
import Path (File, Path, Rel, toFilePath)

data ParseInput = ParseInput
  { -- | How the module is named in every fact and finding.
    parseInputRelPath :: !(Path Rel File),
    -- | @default-extensions@ from the cabal file, before in-file pragmas.
    parseInputDefaultExtensions :: ![Text],
    -- | The module's own text, as it is on disk.
    --
    -- Text rather than a String, so that the text the spans refer to is this
    -- same value whenever CPP has not rewritten it. The parser is what wants a
    -- String, so the parser is what makes one.
    parseInputSource :: !Text
  }

newtype ParsedModule = ParsedModule
  { parsedModuleAst :: Located (HsModule GhcPs)
  }

parseHaskellModule :: ParseInput -> IO (Either (Position, Text) ParsedModule)
parseHaskellModule input = do
  let rp = parseInputRelPath input
  let src = T.unpack (parseInputSource input)
  -- Only ever a name in a message: the source is handed over as text, so nothing
  -- here reads the file.
  let named = toFilePath rp
  eFlags <-
    ExSession.parsePragmasIntoDynFlags
      (baseDynFlags (parseInputDefaultExtensions input))
      ([], [])
      named
      src
  case eFlags of
    Left err -> pure (Left (startOfFile, T.pack err))
    Right flags -> do
      -- Blanked only when there is CPP, and when there is not, the text the
      -- spans refer to is the text that came in rather than a repacking of it.
      let preprocessed = if xopt LangExt.Cpp flags then Just (blankCppDirectives src) else Nothing
      let effective = fromMaybe src preprocessed
      case ExParser.parseFile named flags effective of
        PFailed pst -> pure (Left (lexerPosition pst, "Failed to parse the module."))
        POk _ ast -> pure (Right ParsedModule {parsedModuleAst = ast})

-- | The bare parser configuration, plus the cabal file's @default-extensions@.
-- In-file @LANGUAGE@ pragmas are layered on top of this by the caller.
baseDynFlags :: [Text] -> DynFlags
baseDynFlags = foldl apply (defaultDynFlags fakeSettings)
  where
    apply :: DynFlags -> Text -> DynFlags
    apply flags name =
      case T.stripPrefix "No" name of
        Just rest
          | Just ext <- ExSession.readExtension (T.unpack rest) -> xopt_unset flags ext
        _ -> case ExSession.readExtension (T.unpack name) of
          Just ext -> xopt_set flags ext
          -- An extension the parser does not know is not a parse failure: it
          -- is either a typo in the cabal file or a flag with no syntactic
          -- effect, and neither is this tool's business.
          Nothing -> flags

-- | hopinion never runs a C preprocessor: it has no build, so it does not know
-- what @MIN_VERSION_foo@ expands to. Directive lines are blanked, keeping their
-- line numbers, which leaves every branch of a conditional in the parse.
--
-- That over-approximates: a declaration in a branch the build never compiles is
-- still seen. For a tool that reports what is in a file that is the right
-- direction to be wrong in, and it is what makes a CPP module analysable at all.
blankCppDirectives :: String -> String
blankCppDirectives = unlines . go . lines
  where
    go [] = []
    go (l : ls)
      | isDirective l =
          let (continuation, rest) = spanContinuation l ls
           in map (const "") (l : continuation) ++ go rest
      | otherwise = l : go ls

    spanContinuation :: String -> [String] -> ([String], [String])
    spanContinuation prev ls
      | endsWithBackslash prev = case ls of
          (next : rest) ->
            let (cs, r) = spanContinuation next rest
             in (next : cs, r)
          [] -> ([], [])
      | otherwise = ([], ls)

    endsWithBackslash l = case reverse l of
      ('\\' : _) -> True
      _ -> False

    isDirective s = case dropWhile (== ' ') s of
      ('#' : _) -> True
      _ -> False

startOfFile :: Position
startOfFile = Position {positionLine = 1, positionCol = 1}

lexerPosition :: PState -> Position
lexerPosition pst =
  let rsl = SrcLoc.psRealLoc (loc pst)
   in positionFromGhc (SrcLoc.srcLocLine rsl) (SrcLoc.srcLocCol rsl)
