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
    AnnotationError (..),
    renderAnnotationError,
    parseAnnotation,
    unreadSuppressionsIn,
    suppresses,
    Unused (..),
    OverBroad (..),
    Suppression (..),
    applySuppression,
    suppressionFor,
    suppressionIsFileScoped,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Comment
import Hopinion.Facts.Place
import Hopinion.Facts.Suppression
import Hopinion.Numeric (intToWordClamped, wordToIntClamped)
import Hopinion.Rule
import Hopinion.Rule.Id
import Path (File, Path, Rel)

-- | Every comment that starts with the marker, whether it parses or not. A
-- comment that meant to be a suppression and failed is reported rather than
-- ignored.
annotationsOf :: RuleSet -> ModuleRef -> [CommentFact] -> ([AnnotationFact], [AnnotationProblem])
annotationsOf rs mk = foldr step ([], [])
  where
    step cf (facts, problems)
      | not (meansToBeOne (T.stripStart (commentFactText cf))) = (facts, problems)
      | otherwise = case parseAnnotation rs mk cf of
          Right f -> (f : facts, problems)
          Left err ->
            ( facts,
              AnnotationProblem
                { annotationProblemSpan = commentFactSpan cf,
                  annotationProblemMessage = renderAnnotationError err
                }
                : problems
            )

-- | Every suppression in a file no rule is run over, judged.
--
-- A rule that is never run over a file reports nothing in it, so a suppression
-- written in one answers for nothing and always will. That is the same verdict
-- as a suppression whose rule ran and found nothing to answer for, so it is the
-- same complaint, and the file it happens to be in is not part of it.
--
-- Found by scanning rather than by parsing, since these are the files nothing
-- parses. Every step the scan can take, it takes the way 'parseAnnotation'
-- would: 'meansToBeOne' decides what is a suppression, 'splitAnnotation' reads
-- the rule out of it, and 'namedRule' decides whether this run makes that rule.
-- What is left over is a suppression that names a rule and answers for nothing.
--
-- What the scan cannot ask is where a comment ends, so a suppression is a line:
-- one written over several lines announces itself on exactly one of them, and
-- two on one line are one comment, which the parser would read as one
-- annotation too.
unreadSuppressionsIn :: RuleSet -> Path Rel File -> Text -> ([Unused], [AnnotationProblem])
unreadSuppressionsIn rs rp t =
  partitionEithers
    [ verdict (spanOfLine line col l) (T.drop (wordToIntClamped col - 1) l)
    | (line, l) <- zip [1 ..] (T.lines t),
      Just col <- [markerColumn 0 l]
    ]
  where
    -- Unused on the left, broken on the right, which is the order the two are
    -- answered in.
    verdict :: Span -> Text -> Either Unused AnnotationProblem
    verdict sp fromMarker = case ruleOf fromMarker of
      Right rid ->
        Left
          Unused
            { unusedRule = rid,
              unusedSpan = sp
            }
      Left err ->
        Right
          AnnotationProblem
            { annotationProblemSpan = sp,
              annotationProblemMessage = renderAnnotationError err
            }

    -- From the marker to the end of the line, which is as much of the
    -- suppression as a scan can see: the reason runs on to wherever the comment
    -- ends, and where that is takes a parser.
    spanOfLine :: Word -> Word -> Text -> Span
    spanOfLine line col l =
      Span
        { spanFile = rp,
          spanStart =
            Position
              { positionLine = line,
                positionCol = col
              },
          spanEnd =
            Position
              { positionLine = line,
                positionCol = intToWordClamped (T.length l) + 1
              }
        }

    ruleOf :: Text -> Either AnnotationError RuleId
    ruleOf fromMarker = do
      (_, ruleText', _) <- splitAnnotation fromMarker
      namedRule rs ruleText'

    -- One-based column of the first thing on this line that means to be a
    -- suppression, which is not the first thing that starts like one: a line
    -- mentioning an allowlist can go on to write a real suppression.
    markerColumn :: Word -> Text -> Maybe Word
    markerColumn offset l = case T.breakOn marker l of
      (_, rest) | T.null rest -> Nothing
      (before, rest) ->
        let at = offset + intToWordClamped (T.length before)
         in if meansToBeOne rest
              then Just (at + 1)
              else markerColumn (at + intToWordClamped (T.length marker)) (T.drop (T.length marker) rest)

-- | Whether a comment means to be a suppression, which is what decides between
-- reporting it as a broken one and leaving it alone.
meansToBeOne :: Text -> Bool
meansToBeOne t = any (`T.isPrefixOf` t) markers

-- | The two ways of announcing a suppression: the marker closed, or the marker
-- followed by the rule it names.
--
-- On the marker alone, @[allowlist]@ and @[allowance]@ are comments a run would
-- fail over, and a comment nobody meant as a suppression is the one thing this
-- must not refuse.
--
-- A bare @[allow]@ does mean to be one, and is refused further in for naming no
-- rule.
markers :: [Text]
markers = [T.snoc marker ']', T.snoc marker ':']

marker :: Text
marker = "[allow"

-- | Every way a comment that means to be a suppression fails to be one.
--
-- Typed because each is a different fix, and because the parser and the report
-- would otherwise agree on the wording by copying it.
-- 'AnnotationErrorNotASuppression' is the one that is not a mistake: it is what
-- every comment that is not one answers, and 'annotationsOf' reads it as
-- "nothing to see here" rather than as a problem.
data AnnotationError
  = AnnotationErrorNotASuppression
  | AnnotationErrorInHaddock
  | AnnotationErrorNoClosingBracket
  | AnnotationErrorNoRuleNamed
  | AnnotationErrorTwoRulesAtOneSite
  | AnnotationErrorUnknownRuleId !Text
  | AnnotationErrorRuleIsTurnedOff !RuleId
  | AnnotationErrorRuleIsAboutTheRepository !RuleId
  | AnnotationErrorNoReason
  | AnnotationErrorAttachedToNothing
  deriving (Show, Eq)

renderAnnotationError :: AnnotationError -> Text
renderAnnotationError = \case
  AnnotationErrorNotASuppression -> "not a suppression"
  AnnotationErrorInHaddock -> "A suppression has no business in generated documentation."
  AnnotationErrorNoClosingBracket -> "A suppression needs a closing bracket."
  AnnotationErrorNoRuleNamed -> "A bare [allow] would silently absorb rules added later. Name the rule."
  AnnotationErrorTwoRulesAtOneSite -> "One rule per annotation: two rules at one site means two reasons."
  AnnotationErrorUnknownRuleId t -> T.concat ["Unknown rule id: ", t]
  AnnotationErrorRuleIsTurnedOff rid ->
    T.concat
      [ "This suppresses ",
        unRuleId rid,
        ", which this repository has turned off, so it suppresses nothing. Remove it."
      ]
  AnnotationErrorRuleIsAboutTheRepository rid ->
    T.concat
      [ "This suppresses ",
        unRuleId rid,
        ", which is about the files in the repository rather than about code, so it suppresses nothing. ",
        "Remove it, and turn the rule off in hopinion.yaml if this repository has decided against it."
      ]
  AnnotationErrorNoReason -> "A suppression with no reason is a config exception with extra steps."
  AnnotationErrorAttachedToNothing -> "This suppression sits on its own. Move it against the code it concerns."

parseAnnotation :: RuleSet -> ModuleRef -> CommentFact -> Either AnnotationError AnnotationFact
parseAnnotation rs mk cf = do
  assertNotHaddock
  (fileScoped, ruleText', reason) <- splitAnnotation (T.stripStart (commentFactText cf))
  ruleId' <- namedRule rs ruleText'
  reason' <-
    maybe
      (Left AnnotationErrorNoReason)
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
      if commentFactStyle cf `elem` [CommentStyleHaddockNext, CommentStyleHaddockPrev, CommentStyleHaddockNamed]
        then Left AnnotationErrorInHaddock
        else Right ()

    placement fileScoped = case (fileScoped, commentFactAttachment cf) of
      (AnnotationReachFile, _) -> Right (ScopeKeyOfFile mk, AnnotationPrecisionFile)
      (AnnotationReachSite, AttachmentToDecl d) -> Right (ScopeKeyOfDecl mk d, AnnotationPrecisionScope)
      (AnnotationReachSite, AttachmentToStatement d sp) -> Right (ScopeKeyOfDecl mk d, AnnotationPrecisionStatement sp)
      (AnnotationReachSite, AttachmentToImport i) -> Right (ScopeKeyOfImport mk i, AnnotationPrecisionScope)
      (AnnotationReachSite, AttachmentToFile) -> Left AnnotationErrorAttachedToNothing
      (AnnotationReachSite, AttachmentToExportList) -> Left AnnotationErrorAttachedToNothing
      (AnnotationReachSite, AttachmentToNothing) -> Left AnnotationErrorAttachedToNothing

-- | The rule a suppression names, if this run makes it.
--
-- Three answers rather than two, since the rule set is a repository's to
-- choose. A name nothing answers to is a typo, and the rule the writer meant is
-- still running. A name this run knows and does not run is a suppression left
-- behind by turning that rule off, reported for the same reason one that has
-- outlived its finding is: it answers for nothing.
--
-- A rule about the repository's files is refused as well, because what it
-- finds is in no module, so no suppression could ever answer for it.
namedRule :: RuleSet -> Text -> Either AnnotationError RuleId
namedRule rs t = do
  rid <- maybe (Left (AnnotationErrorUnknownRuleId t)) Right (parseRuleId t)
  case ruleAndUse rs rid of
    Nothing -> Left (AnnotationErrorUnknownRuleId t)
    Just (_, RuleUseTurnedOff) -> Left (AnnotationErrorRuleIsTurnedOff rid)
    Just (r, RuleUseRuns) -> case ruleLevel r of
      LevelRepository -> Left (AnnotationErrorRuleIsAboutTheRepository rid)
      LevelModule -> Right rid
      LevelPackage -> Right rid
      LevelProject -> Right rid

data AnnotationReach
  = AnnotationReachFile
  | AnnotationReachSite

-- | @[allow:RuleId] reason@, or @[allow:file:RuleId] reason@. One rule per
-- annotation and no comma lists, because two rules at one site means two
-- reasons.
splitAnnotation :: Text -> Either AnnotationError (AnnotationReach, Text, Text)
splitAnnotation t = do
  afterMarker <- maybe (Left AnnotationErrorNotASuppression) Right (T.stripPrefix marker t)
  (inside, reason) <- case T.breakOn "]" afterMarker of
    (_, rest) | T.null rest -> Left AnnotationErrorNoClosingBracket
    (inside, rest) -> Right (inside, T.drop 1 rest)
  body <- maybe (Left AnnotationErrorNoRuleNamed) Right (T.stripPrefix ":" inside)
  case T.stripPrefix "file:" body of
    Just rest -> pure (AnnotationReachFile, T.strip rest, reason)
    Nothing ->
      if T.isInfixOf "," body
        then Left AnnotationErrorTwoRulesAtOneSite
        else pure (AnnotationReachSite, T.strip body, reason)

-- | An annotation suppresses a finding when the rule ids match and the
-- annotation reaches the finding's site.
suppresses :: AnnotationFact -> Finding -> Bool
suppresses a f =
  annotationFactRule a == findingRule f
    && scopeKeyModule (annotationFactScope a) == scopeKeyModule (findingScope f)
    && case annotationFactPrecision a of
      AnnotationPrecisionFile -> True
      AnnotationPrecisionScope -> annotationFactScope a == findingScope f
      AnnotationPrecisionStatement sp -> spanContains sp (findingSpan f)

-- | A suppression that answers for nothing: the rule it names, and where it is
-- written.
--
-- The whole annotation is not carried, because the two ways of finding one have
-- nothing more in common. A rule can run over a file and report nothing in it,
-- and a rule can be one that is never run over that file at all; the first
-- knows a scope and a reason and the second cannot, and neither is what a
-- reader is owed. What they are owed is which suppression to remove.
data Unused = Unused
  { unusedRule :: !RuleId,
    unusedSpan :: !Span
  }
  deriving stock (Show, Eq, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Unused)

instance Validity Unused

instance HasCodec Unused where
  codec =
    object "Unused" $
      Unused
        <$> requiredField "rule" "the rule it suppresses" .= unusedRule
        <*> requiredField "span" "where the suppression is" .= unusedSpan

-- | A suppression answering for more than one finding, and for how many.
--
-- A record rather than a pair, so that neither end can be read for the other
-- and the count has a name saying what it counts.
data OverBroad = OverBroad
  { overBroadAnnotation :: !AnnotationFact,
    overBroadCount :: !Word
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
    suppressionUnused :: ![Unused],
    -- | A coarse annotation absorbing several findings is not an error, but it
    -- is the mechanism by which annotations quietly swallow new violations, so
    -- it is reported.
    suppressionOverBroad :: ![OverBroad]
  }
  deriving stock (Show, Eq)

-- | The annotations passed in must be exactly those naming rules this level
-- judges, so that no annotation falls between two levels.
--
-- Exactly one annotation answers for each finding. Asking instead whether an
-- annotation covers any finding at all would let a second annotation over the
-- same code ride along on the first one's back forever.
applySuppression :: [AnnotationFact] -> [Finding] -> Suppression
applySuppression annotations findings =
  Suppression
    { suppressionRemaining = [f | (f, Nothing) <- answered],
      suppressionUnused =
        [ Unused
            { unusedRule = annotationFactRule a,
              unusedSpan = annotationFactSpan a
            }
        | (i, a) <- indexed,
          answersFor i == 0
        ],
      suppressionOverBroad =
        [ OverBroad
            { overBroadAnnotation = a,
              overBroadCount = answersFor i
            }
        | (i, a) <- indexed,
          answersFor i > 1
        ]
    }
  where
    indexed :: [(Word, AnnotationFact)]
    indexed = zip [0 ..] annotations

    responsibleFor :: Finding -> Maybe Word
    responsibleFor f = case sortOn (rank f) [ia | ia <- indexed, suppresses (snd ia) f] of
      ((i, _) : _) -> Just i
      [] -> Nothing

    -- Which annotation answers for each finding, worked out once: both of the
    -- other answers are counts of this.
    answered :: [(Finding, Maybe Word)]
    answered = [(f, responsibleFor f) | f <- findings]

    counts :: M.Map Word Word
    counts = M.fromListWith (+) [(i, 1 :: Word) | (_, Just i) <- answered]

    answersFor :: Word -> Word
    answersFor i = M.findWithDefault 0 i counts

    -- The most precisely placed annotation answers for a finding, then the
    -- nearest, then the earlier one. Any total order would make the choice
    -- deterministic; this one makes it the annotation a reader would say the
    -- finding belongs to.
    rank :: Finding -> (Word, AnnotationFact) -> (Word, Word, Position)
    rank f (_, a) =
      ( specificity (annotationFactPrecision a),
        linesApart (spanStart (annotationFactSpan a)) (spanStart (findingSpan f)),
        spanStart (annotationFactSpan a)
      )

    -- Not @abs (a - b)@: these are 'Word's, and the annotation is above the
    -- finding in every suppression anybody writes, so that subtraction is the
    -- one that goes below zero and comes back as a number larger than any file.
    -- Every annotation above its finding would rank as the furthest away.
    linesApart :: Position -> Position -> Word
    linesApart a b =
      let x = positionLine a
          y = positionLine b
       in if x > y then x - y else y - x

    specificity :: AnnotationPrecision -> Word
    specificity = \case
      AnnotationPrecisionStatement _ -> 0
      AnnotationPrecisionScope -> 1
      AnnotationPrecisionFile -> 2

-- | The suppression that answers for this finding, which is the same text
-- whether it is written into a file or offered to a reader. The reason is left
-- to the caller to finish.
--
-- Two forms, and the finding decides which. A site-scoped comment only attaches
-- to a declaration, to a statement or to an import, so a finding about none of
-- them needs the file-scoped form or the next run would reject the suppression
-- as attached to nothing.
--
-- Both halves of the test are load-bearing and neither implies the other: a
-- comment before the module header has a real span and a file scope, and a
-- generated instance has a declaration scope and no line to point at.
suppressionFor :: Finding -> Text -> Text
suppressionFor f reason =
  T.concat
    [ "-- [allow:",
      if suppressionIsFileScoped f then "file:" else "",
      unRuleId (findingRule f),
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
      ScopeKeyOfFile _ -> True
      ScopeKeyOfDecl _ _ -> False
      ScopeKeyOfImport _ _ -> False
