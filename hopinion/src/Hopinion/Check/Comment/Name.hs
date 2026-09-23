{-# LANGUAGE OverloadedStrings #-}

-- | The names a comment marks as code rather than as prose.
module Hopinion.Check.Comment.Name (markedNames) where

import Data.Char (isUpper)
import Data.Text (Text)
import qualified Data.Text as T

-- | Haddock's @\'Name\'@, and the @\`Name\`@ and @\@Name\@@ spellings people
-- write beside it.
--
-- Marked rather than guessed, because a word bag over prose reports every
-- English word that is also a constructor, and because a person who marked a
-- name meant a reference to code by it.
--
-- Capitalised only, which is what the token stream records: a lower-case name
-- in a comment cannot be told from the same word in a sentence without
-- occurrences this extraction does not produce.
markedNames :: Text -> [Text]
markedNames t =
  [ name
  | (opening, closing) <- [("'", "'"), ("`", "`"), ("@", "@")],
    name <- delimitedBy opening closing t,
    startsCapitalised name,
    T.all isNameChar name
  ]

startsCapitalised :: Text -> Bool
startsCapitalised name = case T.uncons name of
  Just (c, _) -> isUpper c
  Nothing -> False

-- | A qualified name is one name, so the separator is part of it.
isNameChar :: Char -> Bool
isNameChar c = c `notElem` (" \t\n,;:()[]{}\"/" :: String)

-- | What each pair of delimiters encloses, left to right and without nesting,
-- which is all either spelling ever has.
delimitedBy :: Text -> Text -> Text -> [Text]
delimitedBy opening closing t = case T.breakOn opening t of
  (_, fromOpen)
    | T.null fromOpen -> []
    | otherwise ->
        let afterOpen = T.drop (T.length opening) fromOpen
         in case T.breakOn closing afterOpen of
              (_, fromClose) | T.null fromClose -> []
              (inside, fromClose) ->
                inside : delimitedBy opening closing (T.drop (T.length closing) fromClose)
