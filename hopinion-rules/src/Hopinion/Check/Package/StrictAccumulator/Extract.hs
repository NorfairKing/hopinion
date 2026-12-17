{-# LANGUAGE LambdaCase #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks where a fold is.
module Hopinion.Check.Package.StrictAccumulator.Extract (lazyFoldUsesOf) where

import Data.List (nub)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Hs
import qualified GHC.Types.Name.Reader as Rdr
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Package.StrictAccumulator.Fact
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Facts.Place
import Hopinion.Parse (ParsedModule (..))

-- | Every use of a name that could be a lazy fold, applied or not.
--
-- By name, qualified or not, because which function a name is takes the
-- compiler, which the rule asks afterwards.
lazyFoldUsesOf :: ModuleContext -> ParsedModule -> [LHsExpr GhcPs] -> [LazyFoldUse]
lazyFoldUsesOf ctx parsed exprs =
  let imports :: [Imported]
      imports = map (importedOf . unLoc) (hsmodImports (unLoc (parsedModuleAst parsed)))
   in [ LazyFoldUse
          { lazyFoldUseFold = fold,
            lazyFoldUseSpan = sp,
            lazyFoldUseDecl = case scopeOf ctx sp of
              ScopeKeyOfDecl _ d -> Just d
              ScopeKeyOfFile _ -> Nothing
              ScopeKeyOfImport _ _ -> Nothing,
            lazyFoldUseQualifier = qualifier,
            lazyFoldUseOrigin = originOf imports qualifier (lazyFoldName fold),
            lazyFoldUseAlternative = alternativeModuleOf fold >>= importOfModuleIn imports qualifier
          }
      | le <- exprs,
        let sp = spanOfSrcSpan (moduleContextPath ctx) (getLocA le),
        HsVar _ n <- [unLoc le],
        let qualifier = qualifierOf (unLoc n),
        Just fold <- [lazyFoldNamed (rdrText (unLoc n))]
      ]

qualifierOf :: Rdr.RdrName -> Maybe Text
qualifierOf = \case
  Rdr.Qual m _ -> Just (T.pack (moduleNameString m))
  Rdr.Unqual _ -> Nothing
  Rdr.Orig _ _ -> Nothing
  Rdr.Exact _ -> Nothing

-- | One import declaration, as far as telling which names it brings in goes.
data Imported = Imported
  { importedModule :: !Text,
    -- | The alias, or the module's own name when it has none, which is what
    -- a qualified name written through it starts with.
    importedAlias :: !Text,
    importedQualification :: !Qualification,
    -- | The names its import list brings in, when it has a list of names to
    -- bring in rather than none or one of names to hide.
    importedNames :: !(Maybe [Text])
  }

data Qualification
  = QualificationRequired
  | QualificationOptional

importedOf :: ImportDecl GhcPs -> Imported
importedOf decl =
  let name = T.pack (moduleNameString (unLoc (ideclName decl)))
   in Imported
        { importedModule = name,
          importedAlias = maybe name (T.pack . moduleNameString . unLoc) (ideclAs decl),
          importedQualification = case ideclQualified decl of
            NotQualified -> QualificationOptional
            QualifiedPre -> QualificationRequired
            QualifiedPost -> QualificationRequired,
          importedNames = case ideclImportList decl of
            Nothing -> Nothing
            Just (EverythingBut, _) -> Nothing
            Just (Exactly, lies) -> Just (concatMap (namesOf . unLoc) (unLoc lies))
        }

-- | The names an entry of an import list brings in by name.
--
-- Not the methods or constructors of an entry such as @Foldable (..)@, which
-- only the compiler could list.
namesOf :: IE GhcPs -> [Text]
namesOf = \case
  IEVar _ n _ -> [wrappedName n]
  IEThingAbs _ n _ -> [wrappedName n]
  IEThingAll _ n _ -> [wrappedName n]
  IEThingWith _ n _ ns _ -> wrappedName n : map wrappedName ns
  IEModuleContents {} -> []
  IEGroup {} -> []
  IEDoc {} -> []
  IEDocNamed {} -> []

wrappedName :: LIEWrappedName GhcPs -> Text
wrappedName = rdrText . ieWrappedName . unLoc

-- | How a name written with this qualifier, if any, is imported, when the
-- imports alone tell which import it is.
--
-- A qualified name comes through the imports its qualifier names.
-- An unqualified one is only known to come through an import whose list names
-- it: without one, it can come from any import without a list, the Prelude
-- included.
originOf :: [Imported] -> Maybe Text -> Text -> Maybe ImportOf
originOf imports qualifier name =
  let candidates :: [Imported]
      candidates = case qualifier of
        Just q -> [i | i <- imports, importedAlias i == q]
        Nothing ->
          [ i
          | i <- imports,
            QualificationOptional <- [importedQualification i],
            Just names <- [importedNames i],
            name `elem` names
          ]
   in case nub (map importedModule candidates) of
        [_] -> importOfThrough qualifier <$> listToMaybe candidates
        _ -> Nothing

-- | The import of a module that a name from it is best written through: the
-- one with the qualifier the fold was written with, then one that needs no
-- qualifier and no list, then one that needs no qualifier, then any.
importOfModuleIn :: [Imported] -> Maybe Text -> Text -> Maybe ImportOf
importOfModuleIn imports qualifier m =
  let ofModule :: [Imported]
      ofModule = [i | i <- imports, importedModule i == m]
      withQualifier :: [ImportOf]
      withQualifier = case qualifier of
        Just q -> [importOfThrough (Just q) i | i <- ofModule, importedAlias i == q]
        Nothing -> []
      unqualified :: [Imported]
      unqualified = [i | i <- ofModule, QualificationOptional <- [importedQualification i]]
      unqualifiedOpen :: [Imported]
      unqualifiedOpen = [i | i <- unqualified, Nothing <- [importedNames i]]
      qualifiedOnly :: [ImportOf]
      qualifiedOnly = [importOfThrough (Just (importedAlias i)) i | i <- ofModule]
   in listToMaybe
        ( concat
            [ withQualifier,
              map (importOfThrough Nothing) unqualifiedOpen,
              map (importOfThrough Nothing) unqualified,
              qualifiedOnly
            ]
        )

importOfThrough :: Maybe Text -> Imported -> ImportOf
importOfThrough qualifier i =
  ImportOf
    { importOfModule = importedModule i,
      importOfQualifier = qualifier,
      importOfList = maybe ImportListOpen (const ImportListExplicit) (importedNames i)
    }
