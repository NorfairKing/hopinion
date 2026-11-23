{-# LANGUAGE OverloadedStrings #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks which synonyms stand for a scalar. What is shared is how a type is taken
-- apart, and that comes from 'Hopinion.Extract.Ghc'.
module Hopinion.Check.Hs.NewtypeNotSynonym.Extract (scalarSynonymsOf) where

import Data.Text (Text)
import GHC.Hs
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Hs.NewtypeNotSynonym.Fact
import Hopinion.Check.Hs.NoStringError.Extract (errorDeclsOf)
import Hopinion.Check.Hs.NoStringError.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Parse (ParsedModule, parsedModuleDecls)

-- | Every synonym in the module that takes no parameters and stands for a
-- scalar.
--
-- Top-level declarations only, because a synonym cannot be declared anywhere
-- else.
--
-- A synonym with a parameter is left alone, even one that ignores it: a phantom
-- parameter is already a way to tell two of them apart, and a synonym over a
-- variable is shorthand for a shape rather than a name for a value.
--
-- An error synonym for prose is left to 'errorDeclsOf', whose rule asks for a
-- sum type instead, so that one declaration is not given two fixes that
-- disagree.
scalarSynonymsOf :: ModuleContext -> ParsedModule -> [ScalarSynonym]
scalarSynonymsOf ctx parsed =
  let rp = moduleContextPath ctx
      ref = moduleContextRef ctx
      decls = moduleContextDecls ctx
      proseErrors = [errorDeclName ed | ed <- errorDeclsOf ctx parsed, isProseSynonym ed]
   in [ ScalarSynonym
          { scalarSynonymName = name,
            scalarSynonymScalar = scalar,
            scalarSynonymSpan = sp,
            scalarSynonymScope = declScopeOf ref decls sp
          }
      | ldecl <- parsedModuleDecls parsed,
        TyClD _ SynDecl {tcdLName = n, tcdTyVars = tvs, tcdRhs = rhs} <- [unLoc ldecl],
        null (hsQTvExplicit tvs),
        let name = rdrText (unLoc n),
        name `notElem` proseErrors,
        let sp = spanOfLocated rp ldecl,
        Just scalar <- [scalarOf rhs]
      ]

-- | Whether the other rule reports this declaration, which is when it is a
-- synonym and its error is prose.
--
-- [check:ref ProseErrorSynonym]
isProseSynonym :: ErrorDecl -> Bool
isProseSynonym ed =
  let prose = case errorDeclError ed of
        ErrorTypeString -> True
        ErrorTypeText -> True
        ErrorTypeSomethingElse -> False
   in case errorDeclShape ed of
        ErrorDeclShapeSynonym -> prose
        ErrorDeclShapeWrapper -> False

-- | The scalar a type is, if it is one, as the source names it.
--
-- @[Char]@ is @String@ spelled out, so it answers as @String@.
--
-- Qualified or not: 'peelApp' answers with the occurrence name, so
-- @Data.Text.Lazy.Text@ arrives here as @Text@.
scalarOf :: LHsType GhcPs -> Maybe Text
scalarOf lt = case unLoc (peelType lt) of
  HsListTy _ el -> case peelApp el of
    Just ("Char", []) -> Just "String"
    _ -> Nothing
  _ -> case peelApp lt of
    Just (name, []) | name `elem` scalarNames -> Just name
    _ -> Nothing

-- | The types a domain value is written as when nobody gave it a type.
--
-- A list rather than a question put to the compiler, because what makes these
-- scalars is that a reader recognises them on sight as carrying no meaning of
-- their own.
--
-- Two are left out on purpose. @FilePath@ is the business of the rule that asks
-- for a @Path@ instead. @Bool@ is better replaced by a type with two named
-- constructors than wrapped, so a newtype would be the wrong fix to offer.
scalarNames :: [Text]
scalarNames =
  [ "Text",
    "LText",
    "String",
    "Char",
    "ByteString",
    "LByteString",
    "StrictByteString",
    "LazyByteString",
    "ShortByteString",
    "Int",
    "Int8",
    "Int16",
    "Int32",
    "Int64",
    "Integer",
    "Natural",
    "Word",
    "Word8",
    "Word16",
    "Word32",
    "Word64",
    "Double",
    "Float",
    "Rational",
    "Scientific"
  ]
