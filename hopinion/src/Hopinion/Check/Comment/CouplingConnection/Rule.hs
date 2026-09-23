{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Comment.CouplingConnection.Rule (rule) where

import Data.Char (isAlpha)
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
        \ half of it goes missing. Write [tag:Name] here and [ref:Name] there, or\
        \ [check:tag Name] and [check:ref Name].",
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

-- | The first coupling a comment states, which is what the finding is about. A
-- comment saying it twice is still one coupling.
--
-- Read a sentence at a time, because that is the unit a reader means one thing
-- in, and because 'alikePhrases' needs the two halves of what it asks about to
-- have been said about each other rather than a paragraph apart.
--
-- Whitespace is normalised first, since a comment block is several lines joined
-- and a phrase falls across the join as often as not.
couplingPhraseIn :: Text -> Maybe Text
couplingPhraseIn t =
  case concatMap couplingsIn (sentencesOf (T.toLower (T.unwords (T.words t)))) of
    (phrase : _) -> Just phrase
    [] -> Nothing
  where
    couplingsIn :: Text -> [Text]
    couplingsIn s =
      filter (`T.isInfixOf` s) couplingPhrases
        ++ (if asksToKeep s then filter (`T.isInfixOf` s) alikePhrases else [])

-- | Sentences, taken at every mark that ends a clause. An abbreviation splits
-- one sentence into two, which costs a finding and never invents one.
sentencesOf :: Text -> [Text]
sentencesOf = T.split (`elem` (".!?;:" :: String))

-- | Whether a sentence asks for something to be held the way it is, which is
-- what separates an instruction to the next person editing this code from a
-- description of what the code does while it runs.
asksToKeep :: Text -> Bool
asksToKeep s = any ((`elem` keepingWords) . T.filter isAlpha) (T.words s)

keepingWords :: [Text]
keepingWords =
  [ "keep",
    "keeps",
    "kept",
    "keeping",
    "stay",
    "stays",
    "stayed",
    "staying",
    "remain",
    "remains",
    "remained",
    "remaining"
  ]

-- | Prose that says this code and other code are edited together, which needs
-- nothing else in the sentence to mean that.
couplingPhrases :: [Text]
couplingPhrases =
  [ "change together",
    "changed together",
    "changes together",
    "update together",
    "updated together",
    "updates together"
  ]

-- | Prose that says two things are alike, which is a coupling only where the
-- sentence also asks for them to be held that way. On its own it is as likely
-- to be describing what the code does at run time. A replica that is already
-- alike is a state somebody waits for. A replica somebody is told to hold that
-- way is an instruction to whoever edits this next.
--
-- Both lists are short on purpose, and every entry earns its place by having no
-- reading that is not a coupling. The cost of a wrong entry is a finding whose
-- only honest answer is a suppression, and a rule people suppress is a rule they
-- stop reading. So a phrase that merely compares two things, like "the same way"
-- or "must match", is in neither list: that is how most prose describes
-- anything.
alikePhrases :: [Text]
alikePhrases =
  [ "in sync",
    "in lockstep",
    "in tandem"
  ]
