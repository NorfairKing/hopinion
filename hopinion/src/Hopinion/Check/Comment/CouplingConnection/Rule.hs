{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Comment.CouplingConnection.Rule (rule) where

import Data.Char (isAlpha)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Check.Comment.Connection
import Hopinion.Check.Comment.Name (markedNames)
import Hopinion.Comment
import Hopinion.Facts.Module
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
  let couplingsIn :: Text -> [Text]
      couplingsIn original =
        let s = T.toLower original
         in if null (markedNames original)
              then []
              else
                filter (`T.isInfixOf` s) couplingPhrases
                  ++ (if asksToKeep s then filter (`T.isInfixOf` s) alikePhrases else [])
   in case concatMap couplingsIn (sentencesOf (T.unwords (T.words t))) of
        (phrase : _) -> Just phrase
        [] -> Nothing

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
    "remains"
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
