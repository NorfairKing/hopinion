{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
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
annotationsOf mk cfs = foldr step ([], []) cfs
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
      (SiteScoped, AttachedToStatement d sp) ->
        -- An annotation reaches from where it is written to the end of the
        -- statement it is about, so that it also covers the comment it was
        -- written above. Taking the statement's span alone would leave an
        -- annotation unable to suppress a finding about the comment directly
        -- below it, which is the commonest shape there is.
        Right
          ( ScopeOfDecl mk d,
            PrecisionStatement Span {spanStart = spanStart (commentFactSpan cf), spanEnd = spanEnd sp}
          )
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
applySuppression :: [AnnotationFact] -> [Finding] -> Suppression
applySuppression annotations findings =
  Suppression
    { suppressionRemaining = [f | f <- findings, not (any (`suppresses` f) annotations)],
      suppressionUnused = [a | a <- annotations, hits a == 0],
      suppressionOverBroad = [(a, hits a) | a <- annotations, hits a > 1]
    }
  where
    hits a = length [f | f <- findings, suppresses a f]

-- | Directly above the line the finding starts on, and no further up.
--
-- Walking further up, past a comment already sitting there, is what a person
-- would do by hand, and ormolu undoes it: it puts a blank line between a plain
-- comment block and a Haddock block that follows, which detaches the
-- annotation from what it was about. Inserting at the finding's own line lands
-- the annotation between an existing Haddock comment and its declaration,
-- which ormolu leaves alone.
insertionLineFor :: Span -> Int
insertionLineFor sp = locLine (spanStart sp)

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
        [(insertionLineFor (findingSpan f), [findingRule f]) | f <- findings]

    insertOne :: [Text] -> (Int, [RuleId]) -> [Text]
    insertOne acc (line, rules) =
      let (before, after) = splitAt (line - 1) acc
          indent = case after of
            (l : _) -> T.length (T.takeWhile (== ' ') l)
            [] -> 0
       in before ++ map (annotationTextFor indent) rules ++ after
