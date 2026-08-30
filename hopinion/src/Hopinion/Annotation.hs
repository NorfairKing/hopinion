{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Suppression annotations: parsing them, matching them against findings, and
-- reporting the ones that suppress nothing.
--
-- The keystone is that an annotation suppressing nothing is an error. That is
-- what makes on-by-default plus unlimited local escapes safe: suppressions
-- cannot accumulate silently.
module Hopinion.Annotation
  ( annotationsOf,
    parseAnnotation,
    suppresses,
    OverBroad (..),
    Suppression (..),
    applySuppression,
    suppressionFor,
    suppressionIsFileScoped,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Comment
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id

-- | Every comment that starts with the marker, whether it parses or not. A
-- comment that meant to be a suppression and failed is reported rather than
-- ignored.
annotationsOf :: RuleNames -> ModuleRef -> [CommentFact] -> ([AnnotationFact], [AnnotationProblem])
annotationsOf names mk = foldr step ([], [])
  where
    step cf (facts, problems)
      | not (T.isPrefixOf marker (T.stripStart (commentFactText cf))) = (facts, problems)
      | otherwise = case parseAnnotation names mk cf of
          Right f -> (f : facts, problems)
          Left msg -> (facts, AnnotationProblem {annotationProblemSpan = commentFactSpan cf, annotationProblemMessage = msg} : problems)

marker :: Text
marker = "[allow"

parseAnnotation :: RuleNames -> ModuleRef -> CommentFact -> Either Text AnnotationFact
parseAnnotation names mk cf = do
  assertNotHaddock
  (fileScoped, ruleText', reason) <- splitAnnotation (T.stripStart (commentFactText cf))
  ruleId' <- namedRule ruleText'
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

    -- Three answers rather than two, now that the rule set is a repository's to
    -- choose. A name nothing has ever answered to is a typo, and the rule the
    -- writer meant is still running. A name this run knows and does not run is
    -- a suppression left behind by turning that rule off, and it is reported
    -- for the same reason a suppression that has outlived its finding is: it
    -- answers for nothing, and a suppression that answers for nothing is how
    -- suppressions start accumulating in silence.
    namedRule t = do
      rid <- maybe (Left (unknown t)) Right (parseRuleId t)
      case standingIn names rid of
        RuleRuns -> Right rid
        RuleUnheardOf -> Left (unknown t)
        RuleTurnedOff ->
          Left
            ( T.concat
                [ "This suppresses ",
                  t,
                  ", which this repository has turned off, so it suppresses nothing. Remove it."
                ]
            )

    unknown t = T.concat ["Unknown rule id: ", t]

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

-- | @[allow:RuleId] reason@, or @[allow:file:RuleId] reason@. One rule per
-- annotation and no comma lists, because two rules at one site means two
-- reasons.
splitAnnotation :: Text -> Either Text (AnnotationReach, Text, Text)
splitAnnotation t = do
  afterMarker <- maybe (Left "not a suppression") Right (T.stripPrefix marker t)
  (inside, reason) <- case T.breakOn "]" afterMarker of
    (_, rest) | T.null rest -> Left "A suppression needs a closing bracket."
    (inside, rest) -> Right (inside, T.drop 1 rest)
  body <- maybe (Left "A bare [allow] would silently absorb rules added later. Name the rule.") Right (T.stripPrefix ":" inside)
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

-- | A suppression answering for more than one finding, and for how many.
--
-- A record rather than a pair, so that neither end can be read for the other
-- and the count has a name saying what it counts.
data OverBroad = OverBroad
  { overBroadAnnotation :: !AnnotationFact,
    overBroadCount :: !Int
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec OverBroad)

instance Validity OverBroad

instance HasCodec OverBroad where
  codec =
    object "OverBroad" $
      OverBroad
        <$> requiredField "annotation" "the suppression" .= overBroadAnnotation
        <*> requiredField "count" "how many findings it answers for" .= overBroadCount

data Suppression = Suppression
  { suppressionRemaining :: ![Finding],
    -- | Reported and failing, exactly like a violation.
    suppressionUnused :: ![AnnotationFact],
    -- | A coarse annotation absorbing several findings is not an error, but it
    -- is the mechanism by which annotations quietly swallow new violations, so
    -- it is reported.
    suppressionOverBroad :: ![OverBroad]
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
    { suppressionRemaining = [f | (f, Nothing) <- answered],
      suppressionUnused = [a | (i, a) <- indexed, answersFor i == 0],
      suppressionOverBroad =
        [ OverBroad {overBroadAnnotation = a, overBroadCount = answersFor i}
        | (i, a) <- indexed,
          answersFor i > 1
        ]
    }
  where
    indexed :: [(Int, AnnotationFact)]
    indexed = zip [0 ..] annotations

    responsibleFor :: Finding -> Maybe Int
    responsibleFor f = case sortOn (rank f) [ia | ia <- indexed, suppresses (snd ia) f] of
      ((i, _) : _) -> Just i
      [] -> Nothing

    -- Which annotation answers for each finding, worked out once. Both of the
    -- other two answers are counts of this, and asking again per finding and
    -- then again per annotation is the same answer for the product of the work.
    answered :: [(Finding, Maybe Int)]
    answered = [(f, responsibleFor f) | f <- findings]

    counts :: M.Map Int Int
    counts = M.fromListWith (+) [(i, 1 :: Int) | (_, Just i) <- answered]

    answersFor :: Int -> Int
    answersFor i = M.findWithDefault 0 i counts

    -- The most precisely placed annotation answers for a finding, then the
    -- nearest, then the earlier one. Any total order would make the choice
    -- deterministic; this one makes it the annotation a reader would say the
    -- finding belongs to.
    rank :: Finding -> (Int, AnnotationFact) -> (Int, Int, Position)
    rank f (_, a) =
      ( specificity (annotationFactPrecision a),
        abs (positionLine (spanStart (annotationFactSpan a)) - positionLine (spanStart (findingSpan f))),
        spanStart (annotationFactSpan a)
      )

    specificity :: AnnotationPrecision -> Int
    specificity p = case p of
      PrecisionStatement _ -> 0
      PrecisionDecl -> 1
      PrecisionFile -> 2

-- | The suppression that answers for this finding, which is the same text
-- whether it is being written into a file or offered to a reader.
--
-- Two forms, and the finding decides which. A site-scoped comment only attaches
-- to a declaration or to a statement, so a finding that is about neither needs
-- the file-scoped form or the suppression it is offered would be rejected by
-- the next run as attached to nothing.
--
-- Both halves of the test are load-bearing and neither implies the other. A
-- comment before the module header, in an export list, or at the end of a file
-- has a real span and a file scope. A generated instance has a declaration
-- scope and no line to point at, since the file it came from is all its span
-- says.
--
-- The reason is left to the caller to finish.
suppressionFor :: Finding -> Text -> Text
suppressionFor f reason =
  T.concat
    [ "-- [allow:",
      if suppressionIsFileScoped f then "file:" else "",
      ruleIdText (findingRule f),
      "] ",
      reason
    ]

-- | Whether the suppression for this finding has to reach the whole file.
--
-- Exported so the hint a reader is given and the text it offers cannot disagree
-- about which form it is.
suppressionIsFileScoped :: Finding -> Bool
suppressionIsFileScoped f =
  isWholeFileSpan (findingSpan f) || isFileScope (findingScope f)
  where
    isFileScope = \case
      ScopeOfFile _ -> True
      ScopeOfDecl _ _ -> False
