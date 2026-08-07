{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Suppression annotations: parsing them, matching them against findings,
-- reporting the ones that suppress nothing, and inserting them.
--
-- The keystone is that an annotation suppressing nothing is an error. That is
-- what makes on-by-default plus unlimited local escapes safe: suppressions
-- cannot accumulate silently.
module Hopinion.Annotation
  ( adoptionReasonText,
    annotationsOf,
    parseAnnotation,
    suppresses,
    Suppression (..),
    applySuppression,
    insertionLineFor,
    annotationTextFor,
    insertAnnotations,
  )
where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id

-- | Fixed, so the adoption-debt meta-check is a pattern match rather than a
-- string comparison scattered around.
adoptionReasonText :: Text
adoptionReasonText = "pre-existing at adoption"

-- | Every comment that starts with the marker, whether it parses or not. A
-- comment that meant to be a suppression and failed is reported rather than
-- ignored.
annotationsOf :: ModuleKey -> [CommentFact] -> ([AnnotationFact], [AnnotationProblem])
annotationsOf mk = foldr step ([], [])
  where
    step cf (facts, problems)
      | not (T.isPrefixOf marker (T.stripStart (commentFactText cf))) = (facts, problems)
      | otherwise = case parseAnnotation mk cf of
          Right f -> (f : facts, problems)
          Left msg -> (facts, AnnotationProblem {annotationProblemSpan = commentFactSpan cf, annotationProblemMessage = msg} : problems)

marker :: Text
marker = "[ok"

parseAnnotation :: ModuleKey -> CommentFact -> Either Text AnnotationFact
parseAnnotation mk cf = do
  assertNotHaddock
  (fileScoped, ruleText', reason) <- splitAnnotation (T.stripStart (commentFactText cf))
  ruleId' <- maybe (Left (T.pack (unwords ["Unknown rule id:", T.unpack ruleText']))) Right (parseRuleId ruleText')
  reason' <-
    maybe
      (Left "A suppression with no reason is a config exception with extra steps.")
      Right
      (nonEmptyText (T.strip reason))
  (scope, precision) <- placement fileScoped
  pure
    AnnotationFact
      { annotationFactRule = ruleId',
        annotationFactScope = scope,
        annotationFactPrecision = precision,
        annotationFactReason =
          if nonEmptyTextText reason' == adoptionReasonText then ReasonAdoption else ReasonGiven reason',
        annotationFactSpan = commentFactSpan cf
      }
  where
    assertNotHaddock =
      if commentFactStyle cf `elem` [StyleHaddockNext, StyleHaddockPrev, StyleHaddockNamed]
        then Left "A suppression has no business in generated documentation."
        else Right ()

    placement fileScoped = case (fileScoped, commentFactAttachment cf) of
      (FileScoped, _) -> Right (ScopeOfFile mk, PrecisionFile)
      (SiteScoped, AttachedToDecl d) -> Right (ScopeOfDecl mk d, PrecisionDecl)
      (SiteScoped, AttachedToStatement d sp) -> Right (ScopeOfDecl mk d, PrecisionStatement sp)
      (SiteScoped, _) ->
        Left "This suppression is not attached to anything. Move it against the code it concerns."

data AnnotationReach
  = FileScoped
  | SiteScoped
  deriving stock (Show, Eq, Generic)

instance Validity AnnotationReach

-- | @[ok:rule-id] reason@, or @[ok:file:rule-id] reason@. One rule per
-- annotation and no comma lists, because two rules at one site means two
-- reasons.
splitAnnotation :: Text -> Either Text (AnnotationReach, Text, Text)
splitAnnotation t = do
  afterMarker <- maybe (Left "not a suppression") Right (T.stripPrefix marker t)
  (inside, reason) <- case T.breakOn "]" afterMarker of
    (_, rest) | T.null rest -> Left "A suppression needs a closing bracket."
    (inside, rest) -> Right (inside, T.drop 1 rest)
  body <- maybe (Left "A bare [ok] would silently absorb rules added later. Name the rule.") Right (T.stripPrefix ":" inside)
  case T.stripPrefix "file:" body of
    Just rest -> pure (FileScoped, T.strip rest, reason)
    Nothing ->
      if T.isInfixOf "," body
        then Left "One rule per annotation: two rules at one site means two reasons."
        else pure (SiteScoped, T.strip body, reason)

-- | An annotation suppresses a finding when the rule ids match and the
-- annotation reaches the finding's site.
suppresses :: AnnotationFact -> Finding -> Bool
suppresses a f =
  annotationFactRule a == findingRule f
    && scopeKeyModule (annotationFactScope a) == scopeKeyModule (findingScope f)
    && case annotationFactPrecision a of
      PrecisionFile -> True
      PrecisionDecl -> annotationFactScope a == findingScope f
      PrecisionStatement sp -> spanContains sp (findingSpan f)

data Suppression = Suppression
  { suppressionRemaining :: ![Finding],
    -- | Reported and failing, exactly like a violation.
    suppressionUnused :: ![AnnotationFact],
    -- | A coarse annotation absorbing several findings is not an error, but it
    -- is the mechanism by which annotations quietly swallow new violations, so
    -- it is reported.
    suppressionOverBroad :: ![(AnnotationFact, Int)]
  }
  deriving stock (Show, Eq, Generic)

instance Validity Suppression

-- | The annotations passed in must be exactly those naming rules this level
-- judges, so that no annotation falls between two levels.
--
-- Exactly one annotation answers for each finding. Asking instead whether an
-- annotation covers any finding at all would let a second annotation over the
-- same code ride along on the first one's back forever, which is the accumulation
-- this mechanism exists to prevent.
applySuppression :: [AnnotationFact] -> [Finding] -> Suppression
applySuppression annotations findings =
  Suppression
    { suppressionRemaining = [f | f <- findings, null (responsibleFor f)],
      suppressionUnused = [a | (i, a) <- indexed, answersFor i == 0],
      suppressionOverBroad = [(a, answersFor i) | (i, a) <- indexed, answersFor i > 1]
    }
  where
    indexed :: [(Int, AnnotationFact)]
    indexed = zip [0 ..] annotations

    responsibleFor :: Finding -> [Int]
    responsibleFor f = take 1 (map fst (sortOn (rank f) [ia | ia <- indexed, suppresses (snd ia) f]))

    answered :: [Int]
    answered = concatMap responsibleFor findings

    answersFor :: Int -> Int
    answersFor i = length (filter (== i) answered)

    -- The most precisely placed annotation answers for a finding, then the
    -- nearest, then the earlier one. Any total order would make the choice
    -- deterministic; this one makes it the annotation a reader would say the
    -- finding belongs to.
    rank :: Finding -> (Int, AnnotationFact) -> (Int, Int, Loc)
    rank f (_, a) =
      ( specificity (annotationFactPrecision a),
        abs (locLine (spanStart (annotationFactSpan a)) - locLine (spanStart (findingSpan f))),
        spanStart (annotationFactSpan a)
      )

    specificity :: AnnotationPrecision -> Int
    specificity p = case p of
      PrecisionStatement _ -> 0
      PrecisionDecl -> 1
      PrecisionFile -> 2

-- | Directly above the code the finding is about, below any comment already
-- sitting there.
--
-- Two things force this, and they pull in the same direction. Above an
-- existing comment, the annotation's reason would run on into that comment,
-- because a reason continues onto the following comment lines and nothing
-- distinguishes "the rest of my reason" from "the comment I am about". And
-- above an existing Haddock comment, ormolu inserts a blank line, which
-- detaches the annotation from what it was about.
insertionLineFor :: [Text] -> Span -> Int
insertionLineFor ls sp = go (locLine (spanStart sp))
  where
    lineMap = M.fromList (zip [(1 :: Int) ..] ls)
    lastLine = maybe 0 fst (M.lookupMax lineMap)
    go n
      | n > lastLine = locLine (spanStart sp)
      | otherwise = case M.lookup n lineMap of
          Just line | isCommentOnly line -> go (n + 1)
          _ -> n
    isCommentOnly line =
      let s = T.strip line
       in T.isPrefixOf "--" s || T.isPrefixOf "{-" s

annotationTextFor :: Int -> RuleId -> Text
annotationTextFor indent ruleId' =
  T.concat
    [ T.replicate indent " ",
      "-- [ok:",
      ruleIdText ruleId',
      "] ",
      adoptionReasonText
    ]

-- | Every finding gets a suppression at the site the report told the reader
-- about, so that running the tool again is clean and running @annotate@ again
-- is a no-op.
insertAnnotations :: [Finding] -> [Text] -> [Text]
insertAnnotations findings ls =
  foldl insertOne ls (sortOn (Down . fst) (M.toList byLine))
  where
    byLine :: M.Map Int [RuleId]
    byLine =
      M.fromListWith
        (\a b -> filter (`notElem` b) a ++ b)
        [(insertionLineFor ls (findingSpan f), [findingRule f]) | f <- findings]

    insertOne :: [Text] -> (Int, [RuleId]) -> [Text]
    insertOne acc (line, rules) =
      let (before, after) = splitAt (line - 1) acc
          indent = case after of
            (l : _) -> T.length (T.takeWhile (== ' ') l)
            [] -> 0
       in before ++ map (annotationTextFor indent) rules ++ after
