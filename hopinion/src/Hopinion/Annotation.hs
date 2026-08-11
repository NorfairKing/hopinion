{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Suppression annotations: parsing them, matching them against findings,
-- reporting the ones that suppress nothing, and inserting them.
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
    linesByNumber,
    insertionLineFor,
    suppressionFor,
    annotationPlan,
    insertAt,
    annotateFile,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Validity
import GHC.Generics (Generic)
import Hopinion.Comment
import Hopinion.Facts
import Hopinion.Project (SourceRoot, sourceFileIn)
import Hopinion.Rule
import Hopinion.Rule.Id
import Path (toFilePath)

-- | Every comment that starts with the marker, whether it parses or not. A
-- comment that meant to be a suppression and failed is reported rather than
-- ignored.
annotationsOf :: ModuleRef -> [CommentFact] -> ([AnnotationFact], [AnnotationProblem])
annotationsOf mk = foldr step ([], [])
  where
    step cf (facts, problems)
      | not (T.isPrefixOf marker (T.stripStart (commentFactText cf))) = (facts, problems)
      | otherwise = case parseAnnotation mk cf of
          Right f -> (f : facts, problems)
          Left msg -> (facts, AnnotationProblem {annotationProblemSpan = commentFactSpan cf, annotationProblemMessage = msg} : problems)

marker :: Text
marker = "[allow"

parseAnnotation :: ModuleRef -> CommentFact -> Either Text AnnotationFact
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

-- | Directly above the code the finding is about, below any comment already
-- sitting there.
--
-- ormolu inserts a blank line between a plain comment block and a Haddock
-- block that follows, which would detach an annotation written above one.
-- Inserting at the finding's own line lands the annotation between an
-- existing Haddock comment and its declaration, which ormolu leaves alone.
-- | The file's lines by number, which both of the things below want and
-- neither wants to build per finding.
linesByNumber :: [Text] -> M.Map Int Text
linesByNumber ls = M.fromList (zip [(1 :: Int) ..] ls)

insertionLineFor :: M.Map Int Text -> Span -> Int
insertionLineFor lineMap sp = go (positionLine (spanStart sp))
  where
    lastLine = maybe 0 fst (M.lookupMax lineMap)
    go n
      | n > lastLine = positionLine (spanStart sp)
      | otherwise = case M.lookup n lineMap of
          Just line | isCommentOnly line -> go (n + 1)
          _ -> n
    isCommentOnly line =
      let s = T.strip line
       in T.isPrefixOf "--" s || T.isPrefixOf "{-" s

-- | The suppression that answers for this finding, which is the same text
-- whether it is being written into the file or offered to a reader.
--
-- Two forms, and the finding decides which: a finding about a whole file needs
-- the file-scoped one, because a site-scoped comment at the top of a file
-- attaches to nothing and the next run reports it as a broken suppression. That
-- case arrives with generated code, whose findings are at no line.
--
-- The reason is left to the caller to finish, except when annotating, where the
-- adoption reason is the truthful one.
suppressionFor :: Finding -> Text -> Text
suppressionFor f reason =
  T.concat
    [ "-- [allow:",
      if isWholeFileSpan (findingSpan f) then "file:" else "",
      ruleIdText (findingRule f),
      "] ",
      reason
    ]

-- | Which lines to insert, and where, so that running the tool again is clean
-- and running @annotate@ again is a no-op.
--
-- The plan is separate from applying it because the caller applies it to the
-- file's bytes rather than to this decoded text. Deciding where to insert
-- needs the text; splicing must not touch a byte it did not put there.
annotationPlan :: [Finding] -> [Text] -> M.Map Int [Text]
annotationPlan findings ls = M.mapWithKey indented byLine
  where
    -- By the text rather than by the rule, because two findings of one rule at
    -- one line can want different text: one about the file and one about the
    -- code in it.
    byLine :: M.Map Int [Text]
    byLine =
      M.fromListWith
        (\a b -> filter (`notElem` b) a ++ b)
        [ (insertionLineFor lineMap (findingSpan f), [suppressionFor f adoptionReasonText])
        | f <- findings
        ]

    lineMap = linesByNumber ls

    indented line texts =
      let indent = maybe 0 (T.length . T.takeWhile (== ' ')) (M.lookup line lineMap)
       in map (T.append (T.replicate indent " ")) texts

-- | Splice new elements in above the given one-based positions, working from
-- the bottom so that earlier insertions do not move later ones.
insertAt :: M.Map Int [a] -> [a] -> [a]
insertAt plan xs = foldl insertOne xs (sortOn (Down . fst) (M.toList plan))
  where
    insertOne acc (line, new) =
      let (before, after) = splitAt (line - 1) acc
       in before ++ new ++ after

-- | Insert a suppression above every finding in one file, and say how many were
-- inserted.
--
-- Rewriting happens on the file's bytes, not on decoded text.
--
-- Reading is deliberately lenient, because a byte sequence this tool cannot
-- decode is not the same problem as a module that does not parse. Writing the
-- decoded text back would turn that leniency into data loss: every byte the
-- decoder replaced would be replaced on disk too. Lines are bytes between
-- newlines whatever the encoding, so splitting there and splicing in the new
-- lines leaves every existing byte exactly as it was, trailing newline
-- included.
annotateFile :: SourceRoot -> [Finding] -> RelPath -> IO Int
annotateFile root findings relFile =
  -- annotate is a development command run at a repository root, so every
  -- reported path is one this root can resolve.
  case sourceFileIn root relFile of
    Nothing -> pure 0
    Just path -> do
      let mine = [f | f <- findings, spanFile (findingSpan f) == relFile]
      raw <- BS.readFile (toFilePath path)
      let byteLines = splitOnNewline raw
      let plan = annotationPlan mine (map (TE.decodeUtf8With TE.lenientDecode) byteLines)
      let annotated = insertAt (M.map (map TE.encodeUtf8) plan) byteLines
      BS.writeFile (toFilePath path) (spliceLines raw annotated)
      pure (length annotated - length byteLines)

-- | The file's lines, as bytes. A trailing newline leaves no empty line after
-- it, so that rejoining is the identity when nothing was inserted.
splitOnNewline :: BS.ByteString -> [BS.ByteString]
splitOnNewline bs
  | BS.null bs = []
  | otherwise =
      let pieces = BS8.split '\n' bs
       in if BS.isSuffixOf (BS8.pack "\n") bs then init' pieces else pieces
  where
    init' xs = take (length xs - 1) xs

-- | Rejoin, keeping the original file's answer to whether it ends in a newline.
spliceLines :: BS.ByteString -> [BS.ByteString] -> BS.ByteString
spliceLines original ls =
  let joined = BS8.intercalate (BS8.pack "\n") ls
   in if BS.null original || BS.isSuffixOf (BS8.pack "\n") original
        then BS.append joined (BS8.pack "\n")
        else joined
