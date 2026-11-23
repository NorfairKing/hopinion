{-# LANGUAGE LambdaCase #-}

-- | Beside the rule rather than in the shared extraction, because nothing else
-- asks how strict a field is or which comment is about it. What is shared is
-- what a comment is attached to, and that comes from 'Hopinion.Comment'.
module Hopinion.Check.Hs.StrictFields.Extract (lazyFieldsOf) where

import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as T
import qualified GHC.Data.EnumSet as EnumSet
import GHC.Hs
import qualified GHC.LanguageExtensions as LangExt
import GHC.Types.SrcLoc (unLoc)
import Hopinion.Check.Hs.StrictFields.Fact
import Hopinion.Comment
import Hopinion.Extract.Ghc
import Hopinion.Facts.Module
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression
import Hopinion.Parse (ParsedModule (..))
import Path (File, Path, Rel)

-- | Every field of a data declaration in the module that is lazy, with no
-- comment about it.
--
-- Over the data definitions rather than the declarations, because a data
-- family instance has fields to make strict as well, and both are one
-- definition.
-- A newtype has no field to annotate, since its constructor is erased.
-- The constructors of a @type data@ declaration exist only in types, so they
-- have no fields at run time to be lazy in.
lazyFieldsOf :: ModuleContext -> ParsedModule -> [HsDataDefn GhcPs] -> [LazyField]
lazyFieldsOf ctx parsed defns =
  let rp = moduleContextPath ctx
      ref = moduleContextRef ctx
      decls = moduleContextDecls ctx
      unmarked = unmarkedFieldsIn parsed
      reasons = reasonsIn ctx
   in [ LazyField
          { lazyFieldName = fieldName field,
            lazyFieldSpan = fieldSpan field,
            lazyFieldScope = declScopeOf ref decls (fieldSpan field)
          }
      | defn <- defns,
        DataTypeCons False lcons <- [dd_cons defn],
        slot <- slotsOf (map (constructorFieldsOf rp . unLoc) lcons),
        let field = fieldSlotField slot,
        isLazy unmarked (fieldStrictness field),
        not (any (explains slot) reasons)
      ]

-- | What a field with no strictness annotation is.
data Unmarked
  = UnmarkedLazy
  | UnmarkedStrict

-- | @Strict@ as well as @StrictData@, because @Strict@ implies the other only
-- when a pragma names it, and the cabal file's @default-extensions@ are named
-- one at a time.
unmarkedFieldsIn :: ParsedModule -> Unmarked
unmarkedFieldsIn parsed =
  if any (`EnumSet.member` parsedModuleExtensions parsed) [LangExt.StrictData, LangExt.Strict]
    then UnmarkedStrict
    else UnmarkedLazy

-- | A @~@ makes a field lazy whatever the extensions say, so a field marked
-- with one is held to the same comment as a field that is lazy by default.
isLazy :: Unmarked -> SrcStrictness -> Bool
isLazy unmarked = \case
  SrcLazy -> True
  SrcStrict -> False
  NoSrcStrict -> case unmarked of
    UnmarkedLazy -> True
    UnmarkedStrict -> False

-- | The comments that can say why a field is lazy.
--
-- A suppression is a comment too, and it is left out: it answers for a
-- finding by naming a rule, and counting it as the reason would leave the
-- suppression nothing to suppress.
reasonsIn :: ModuleContext -> [CommentFact]
reasonsIn ctx =
  let suppressions =
        map annotationFactSpan (moduleContextAnnotations ctx)
          ++ map annotationProblemSpan (moduleContextAnnotationProblems ctx)
   in [ cf
      | cf <- moduleContextComments ctx,
        commentFactStyle cf /= CommentStylePragma,
        not (T.null (T.strip (commentFactText cf))),
        commentFactSpan cf `notElem` suppressions
      ]

data Field = Field
  { fieldName :: !LazyFieldName,
    fieldSpan :: !Span,
    fieldStrictness :: !SrcStrictness
  }

-- | One constructor's fields, and the positions that bound the room around
-- them in which a comment is about one of them.
data ConstructorFields = ConstructorFields
  { constructorFieldsStart :: !Position,
    constructorFieldsNameEnd :: !Position,
    constructorFieldsEnd :: !Position,
    constructorFieldsFields :: ![Field]
  }

-- | A field, and the room around it in which a comment is about it.
data FieldSlot = FieldSlot
  { fieldSlotField :: !Field,
    -- | The field before it in the same constructor, if there is one.
    fieldSlotPrevious :: !(Maybe Span),
    -- | Where the room above the field starts, which is where whatever comes
    -- before the field in its constructor ends.
    fieldSlotAfter :: !Position,
    -- | Where the room below the field ends, which is where whatever comes
    -- after it starts.
    fieldSlotBefore :: !Position
  }

slotsOf :: [ConstructorFields] -> [FieldSlot]
slotsOf cons =
  concat
    ( zipWith
        slotsOfConstructor
        cons
        (map (Just . constructorFieldsStart) (drop 1 cons) ++ [Nothing])
    )

-- | The last field of the last constructor has nothing after it to bound its
-- room, so the room ends with the line after the constructor, which is as far
-- as a postfix comment written under it reaches.
slotsOfConstructor :: ConstructorFields -> Maybe Position -> [FieldSlot]
slotsOfConstructor con nextConstructor =
  let fields = constructorFieldsFields con
      previous = Nothing : map (Just . fieldSpan) fields
      lineAfterTheConstructor =
        Position
          { positionLine = positionLine (constructorFieldsEnd con) + 2,
            positionCol = 1
          }
      befores =
        map (spanStart . fieldSpan) (drop 1 fields)
          ++ [fromMaybe lineAfterTheConstructor nextConstructor]
   in zipWith3
        ( \field prev before ->
            FieldSlot
              { fieldSlotField = field,
                fieldSlotPrevious = prev,
                fieldSlotAfter = maybe (constructorFieldsNameEnd con) spanEnd prev,
                fieldSlotBefore = before
              }
        )
        fields
        previous
        befores

-- | Whether a comment is about the field in this slot.
--
-- A comment is about a field when it is written above it, after whatever
-- comes before it, or after it on its own line.
-- A postfix Haddock comment is about what is above it, so it is about a field
-- when written anywhere below it, before whatever comes next.
-- A line comment trailing the field before is about that field rather than
-- this one, even though it ends before this one starts.
explains :: FieldSlot -> CommentFact -> Bool
explains slot cf =
  let c = commentFactSpan cf
      f = fieldSpan (fieldSlotField slot)
      style = commentFactStyle cf
      trailsPrevious = case fieldSlotPrevious slot of
        Just p -> style /= CommentStyleBlock && positionLine (spanStart c) == positionLine (spanEnd p)
        Nothing -> False
      above =
        spanStart c >= fieldSlotAfter slot
          && spanEnd c <= spanStart f
          && style /= CommentStyleHaddockPrev
          && not trailsPrevious
      below =
        spanStart c >= spanEnd f
          && spanStart c < fieldSlotBefore slot
          && (positionLine (spanStart c) == positionLine (spanEnd f) || style == CommentStyleHaddockPrev)
   in above || below

constructorFieldsOf :: Path Rel File -> ConDecl GhcPs -> ConstructorFields
constructorFieldsOf rp con =
  let spanOf :: LIdP GhcPs -> Span
      spanOf = spanOfSrcSpan rp . getLocA
      (firstName, lastName, written) = case con of
        ConDeclH98 {con_name = n, con_args = args} -> (n, n, h98Fields args)
        ConDeclGADT {con_names = ns, con_g_args = args} -> (NE.head ns, NE.last ns, gadtFields args)
      nameEnd = spanEnd (spanOf lastName)
      fields = fieldsWith rp (rdrText (unLoc firstName)) written
   in ConstructorFields
        { constructorFieldsStart = spanStart (spanOf firstName),
          constructorFieldsNameEnd = nameEnd,
          constructorFieldsEnd = maybe nameEnd (spanEnd . fieldSpan . NE.last) (NE.nonEmpty fields),
          constructorFieldsFields = fields
        }

-- | A constructor's fields, as records or as positions.
data Written
  = WrittenRecord ![LConDeclField GhcPs]
  | WrittenPositional ![LBangType GhcPs]

h98Fields :: HsConDeclH98Details GhcPs -> Written
h98Fields = \case
  RecCon lfs -> WrittenRecord (unLoc lfs)
  PrefixCon _ args -> WrittenPositional (map hsScaledThing args)
  InfixCon l r -> WrittenPositional [hsScaledThing l, hsScaledThing r]

gadtFields :: HsConDeclGADTDetails GhcPs -> Written
gadtFields = \case
  RecConGADT _ lfs -> WrittenRecord (unLoc lfs)
  PrefixConGADT _ args -> WrittenPositional (map hsScaledThing args)

fieldsWith :: Path Rel File -> T.Text -> Written -> [Field]
fieldsWith rp constructor = \case
  WrittenRecord lfs -> mapMaybe (recordField rp) lfs
  WrittenPositional tys ->
    [ Field
        { fieldName = LazyFieldNamePositional constructor position,
          fieldSpan = spanOfSrcSpan rp (getLocA ty),
          fieldStrictness = strictnessOf ty
        }
    | (position, ty) <- zip [1 ..] tys
    ]

-- | One declared field, however many names it gives its type.
recordField :: Path Rel File -> LConDeclField GhcPs -> Maybe Field
recordField rp lf = do
  let field = unLoc lf
  names <- NE.nonEmpty (map (rdrText . unLoc . foLabel . unLoc) (cd_fld_names field))
  pure
    Field
      { fieldName = LazyFieldNameRecord names,
        fieldSpan = spanOfSrcSpan rp (getLocA lf),
        fieldStrictness = strictnessOf (cd_fld_type field)
      }

-- | A documented type carries its annotation inside the documentation.
strictnessOf :: LBangType GhcPs -> SrcStrictness
strictnessOf lt = case unLoc lt of
  HsBangTy _ (HsBang _ strictness) _ -> strictness
  HsDocTy _ inner _ -> strictnessOf inner
  _ -> NoSrcStrict
