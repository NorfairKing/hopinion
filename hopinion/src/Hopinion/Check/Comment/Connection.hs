{-# LANGUAGE OverloadedStrings #-}

-- | What connects one comment to code somewhere else, shared by the rules that
-- ask for such a connection.
--
-- Here rather than in either rule, because a repository that has written one of
-- these has answered both rules, and two copies of what counts would be two
-- answers to that.
module Hopinion.Check.Comment.Connection
  ( scopesWithAConnection,
    hasConnection,
  )
where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Comment
import Hopinion.Facts.Module
import Hopinion.Facts.Place
import Hopinion.Rule

-- | The scopes a connection was written in, which is coarser than the comment
-- it was written on.
--
-- A scope rather than a comment block, because the two halves are routinely
-- written apart: a Haddock line carrying the annotation and the prose under it
-- are two blocks, since a change of comment style ends one. They are one
-- declaration, which is also the granularity a suppression is matched at, so it
-- is the granularity a reader can predict.
scopesWithAConnection :: ModuleContext -> Set ScopeKey
scopesWithAConnection mf =
  S.fromList
    [ scopeOfComment (moduleContextRef mf) cf
    | cf <- moduleContextComments mf,
      hasConnection (commentFactText cf)
    ]

-- | Whether a comment carries a half of a tagref or a marginalia pair.
--
-- Only the paired forms count. A bare marginalia @[check]@ asks a reviewer to
-- look at this code and says nothing about any other code, which is the thing
-- that was missing.
hasConnection :: Text -> Bool
hasConnection = any isConnection . bracketed

-- | What each bracket in the text holds, without the brackets.
--
-- Both grammars announce themselves with a bracket and disagree on everything
-- inside it, so the inside is read once here and judged once below.
bracketed :: Text -> [Text]
bracketed t = case T.breakOn "[" t of
  (_, fromOpen)
    | T.null fromOpen -> []
    | otherwise -> case T.breakOn "]" (T.drop 1 fromOpen) of
        (_, fromClose) | T.null fromClose -> []
        (inside, fromClose) -> inside : bracketed (T.drop 1 fromClose)

-- | Every spelling of one half of a pair, each of which has to name the other
-- half: an annotation naming nothing connects nothing.
isConnection :: Text -> Bool
isConnection inside =
  let named :: Text -> Bool
      named m = maybe False (not . T.null . T.strip) (T.stripPrefix m (T.stripStart inside))
   in any named ["tag:", "ref:", "check:tag ", "check:ref "]
