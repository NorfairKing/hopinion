{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks where a module could call @fromString@.
module Hopinion.Check.Package.NoByteStringLiteral.Extract (fromStringSitesOf) where

import qualified GHC.Data.EnumSet as EnumSet
import GHC.Data.FastString (FastString)
import qualified GHC.Data.Strict as Strict
import qualified GHC.LanguageExtensions as LangExt
import GHC.Parser.Lexer (Token (..))
import qualified GHC.Types.SrcLoc as SrcLoc
import Hopinion.Check.Package.NoByteStringLiteral.Fact
import Hopinion.Extract.Ghc (spanOfSrcSpan)
import Hopinion.Facts.Module
import Hopinion.Facts.Place
import Hopinion.Parse (ParsedModule (..), SourceToken (..))

-- | Every place the module could call @fromString@: each use of that name, and,
-- when the module has @OverloadedStrings@ on, each string literal and each
-- quasi-quote, since what a quasi-quote expands to can be a string literal.
--
-- Without @OverloadedStrings@ a string literal is always a 'String', so there
-- is nothing to ask the compiler about it.
--
-- From the tokens rather than the parse tree, because a literal in a pattern
-- goes through @fromString@ as one in an expression does, and the tokens hold
-- both without telling them apart.
fromStringSitesOf :: ModuleContext -> ParsedModule -> [FromStringSite]
fromStringSitesOf ctx parsed =
  let overloaded :: Bool
      overloaded = EnumSet.member LangExt.OverloadedStrings (parsedModuleExtensions parsed)
      siteSpan :: Span -> Token -> Maybe Span
      siteSpan sp = \case
        ITvarid name | isFromString name -> Just sp
        ITqvarid (_, name) | isFromString name -> Just sp
        ITstring _ _ | overloaded -> Just sp
        ITstringMulti _ _ | overloaded -> Just sp
        ITquasiQuote (_, _, body) | overloaded -> Just (quoteBodySpan body)
        ITqQuasiQuote (_, _, _, body) | overloaded -> Just (quoteBodySpan body)
        _ -> Nothing
      -- The compiler records what a quasi-quote expanded to at the quote's
      -- body rather than at the whole quasi-quote.
      quoteBodySpan :: SrcLoc.PsSpan -> Span
      quoteBodySpan body = spanOfSrcSpan (moduleContextPath ctx) (SrcLoc.RealSrcSpan (SrcLoc.psRealSpan body) Strict.Nothing)
   in [ FromStringSite
          { fromStringSiteSpan = sp,
            fromStringSiteDecl = case scopeOf ctx sp of
              ScopeKeyOfDecl _ d -> Just d
              ScopeKeyOfFile _ -> Nothing
              ScopeKeyOfImport _ _ -> Nothing
          }
      | SourceToken token tokenSpan <- parsedModuleTokens parsed,
        Just sp <- [siteSpan tokenSpan token]
      ]

isFromString :: FastString -> Bool
isFromString = (== "fromString")
