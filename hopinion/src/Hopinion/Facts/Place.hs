{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where in the repository something is, and what it is about.
--
-- Two answers to two different questions, and every finding carries both. A
-- span is exact and is what a person is shown; a scope key is coarse, survives
-- the code around it being edited, and is what a suppression is matched on.
module Hopinion.Facts.Place
  ( Position (..),
    positionFromGhc,
    Span (..),
    spanText,
    parseSpan,
    wholeFileSpan,
  )
where

import Autodocodec
import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as T
import Data.Validity
import Data.Validity.Path ()
import GHC.Generics (Generic)
import Hopinion.Facts.Name
import Path (File, Path, Rel, parseRelFile)

-- | 'Word' rather than 'Int', because half of an 'Int' is a line number that
-- cannot exist.
data Position = Position
  { positionLine :: !Word,
    positionCol :: !Word
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Position)

-- | Both are one-based, which the type cannot say on its own: a 'Word' rules
-- out the negative half and leaves zero. GHC counts from one, every renderer
-- counts from one, and a line zero has never been anything but a mistake.
instance Validity Position where
  validate p =
    mconcat
      [ genericValidate p,
        declare "the line is one-based" (positionLine p >= 1),
        declare "the column is one-based" (positionCol p >= 1)
      ]

-- | A position out of the numbers GHC counts with, which start at one.
--
-- Clamped rather than trusted, because this is the only place that has to know
-- they are one-based: a zero arriving here would otherwise be a line number
-- near two to the sixty-fourth rather than a place a reader can look at.
positionFromGhc :: Int -> Int -> Position
positionFromGhc line col =
  Position {positionLine = oneBased line, positionCol = oneBased col}
  where
    oneBased :: Int -> Word
    oneBased = fromIntegral . max 1

instance HasCodec Position where
  codec =
    object "Position" $
      Position
        <$> requiredField "line" "one-based line" .= positionLine
        <*> requiredField "col" "one-based column" .= positionCol

-- | A range in one file.
--
-- The file is on the span rather than on each end. Both ends are always in the
-- same file, so carrying it twice makes a disagreement representable without
-- making it mean anything, and it was most of what the fact files weighed.
data Span = Span
  { spanFile :: !(Path Rel File),
    spanStart :: !Position,
    spanEnd :: !Position
  }
  deriving stock (Show, Eq, Ord, Generic)
  deriving (FromJSON, ToJSON) via (Autodocodec Span)

instance Validity Span

-- | A span in one column, as @startLine:startCol-endLine:endCol file@.
--
-- One column per rule rather than five, and no conversion written out by hand
-- at each of them.
--
-- The numbers come first so that the rest of the text is the path, whatever is
-- in it. A path may hold a colon or a space; it may not hold a newline, and
-- nothing here needs it to.
spanText :: Span -> Text
spanText sp =
  T.concat
    [ T.pack (show (positionLine (spanStart sp))),
      ":",
      T.pack (show (positionCol (spanStart sp))),
      "-",
      T.pack (show (positionLine (spanEnd sp))),
      ":",
      T.pack (show (positionCol (spanEnd sp))),
      " ",
      relPathText (spanFile sp)
    ]

parseSpan :: Text -> Maybe Span
parseSpan t = do
  let (positions, rest) = T.breakOn " " t
  file <- parseRelFile (T.unpack (T.drop 1 rest))
  (start, end) <- twoOf "-" positions
  startPos <- position start
  endPos <- position end
  pure Span {spanFile = file, spanStart = startPos, spanEnd = endPos}
  where
    twoOf sep s = case T.splitOn sep s of
      [a, b] -> Just (a, b)
      _ -> Nothing

    position s = do
      (l, c) <- twoOf ":" s
      Position <$> number l <*> number c

    number s = case T.decimal s of
      Right (n, "") -> Just n
      _ -> Nothing

instance HasCodec Span where
  codec =
    object "Span" $
      Span
        <$> requiredFieldWith "file" relPathCodec "repo-relative path" .= spanFile
        <*> requiredField "start" "inclusive start" .= spanStart
        <*> requiredField "end" "exclusive end" .= spanEnd

-- | A whole file, for a finding whose subject is the file rather than anything
-- in it.
wholeFileSpan :: Path Rel File -> Span
wholeFileSpan rp =
  let start = Position {positionLine = 1, positionCol = 1}
   in Span {spanFile = rp, spanStart = start, spanEnd = start}
