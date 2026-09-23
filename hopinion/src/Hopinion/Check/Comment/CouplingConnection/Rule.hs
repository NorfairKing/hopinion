{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Comment.CouplingConnection.Rule (rule) where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Comment
import Hopinion.Facts.Module
import Hopinion.Facts.Place
import Hopinion.Rule
import Hopinion.Rule.Id

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "CommentCouplingConnection",
      ruleText = "A comment that couples two places carries a tag or a ref.",
      ruleWhy =
        "Prose saying that two places move together names neither of them to a\
        \ tool, so nothing brings a reader to the other one when this changes. A\
        \ tag and a ref do, and tagref and marginalia report the pair when one\
        \ half of it goes missing.",
      ruleImpl = ModuleRule (FromSource check)
    }

check :: ModuleContext -> CheckResult
check mf =
  let connected = scopesWithAConnection mf
      scopeOf = scopeOfComment (moduleContextRef mf)
   in findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingScope = scopeOf cf,
              findingSpan = commentFactSpan cf,
              findingMessage = T.concat ["A coupling written as prose: \"", phrase, "\"."]
            }
        | cf <- moduleContextComments mf,
          commentFactStyle cf /= StylePragma,
          not (S.member (scopeOf cf) connected),
          Just phrase <- [couplingPhraseIn (commentFactText cf)]
        ]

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
isConnection inside = any named ["tag:", "ref:", "check:tag ", "check:ref "]
  where
    named :: Text -> Bool
    named m = maybe False (not . T.null . T.strip) (T.stripPrefix m (T.stripStart inside))

-- | The first coupling phrase a comment holds, which is what the finding is
-- about. A comment saying it twice is still one coupling.
--
-- Whitespace is normalised first, because a comment block is several lines
-- joined and a phrase falls across the join as often as not.
couplingPhraseIn :: Text -> Maybe Text
couplingPhraseIn t =
  let normalised = T.toLower (T.unwords (T.words t))
   in case filter (`T.isInfixOf` normalised) couplingPhrases of
        (phrase : _) -> Just phrase
        [] -> Nothing

-- | Prose that says this code and other code move together.
--
-- Short on purpose, and every entry says a coupling and nothing else. The cost
-- of a wrong entry is a finding whose only honest answer is a suppression, and a
-- rule people suppress is a rule they stop reading. So a phrase that merely
-- compares two things, like "the same way" or "must match", is not here: that is
-- how most prose describes anything.
couplingPhrases :: [Text]
couplingPhrases =
  [ "in sync",
    "in lockstep",
    "in tandem",
    "hand in hand",
    "vice versa",
    "counterpart",
    "change together",
    "changed together",
    "changes together"
  ]
