{-# LANGUAGE OverloadedStrings #-}

-- | [check:ref BareTodo]
module Hopinion.Check.Comment.BareTodo (rule) where

import Data.Char (isAlphaNum, isDigit, isUpper)
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Facts
import Hopinion.Rule
import Hopinion.Rule.Id

rule :: Rule
rule =
  Rule
    { ruleId = CommentBareTodo,
      ruleLevel = LevelModule,
      ruleClass = ClassError,
      ruleGuide = GuideRef "comments.md" "A bare TODO: do it, reference an issue, or say concretely what is missing",
      ruleText = "A TODO needs an issue reference or a URL saying where the follow-up is tracked.",
      ruleImpl = ImplModule check
    }

check :: ModuleFacts -> CheckResult
check mf =
  findingsResult
    [ Finding
        { findingRule = CommentBareTodo,
          findingScope = scopeOfComment (moduleFactsModule mf) cf,
          findingSpan = commentFactSpan cf,
          findingMessage = "A bare TODO. Reference an issue or a URL, or do it."
        }
      | cf <- moduleFactsComments mf,
        commentFactStyle cf /= StylePragma,
        hasBareTodo (commentFactText cf)
    ]

-- [ok:comment/bare-todo] A rule's own documentation has to name the marker it
-- looks for, and there is nothing to track.
-- | A block is bare when it says TODO and carries no reference anywhere in the
-- block. Searching the whole block rather than the offending line is
-- deliberate: a reason spanning three lines is one comment, so a reference on
-- the next line still answers "where is this tracked".
hasBareTodo :: Text -> Bool
hasBareTodo t = elem "TODO" (tokens t) && not (hasReference t)

hasReference :: Text -> Bool
hasReference t =
  T.isInfixOf "http://" t
    || T.isInfixOf "https://" t
    || any isIssueNumber (T.words t)
    || any isTicket (tokens t)

-- | A hash and a number, as in @#412@, anywhere in a word.
isIssueNumber :: Text -> Bool
isIssueNumber w = case T.breakOn "#" w of
  (_, after) -> case T.uncons after of
    Just ('#', rest) -> not (T.null (T.takeWhile isDigit rest))
    _ -> False

-- | An upper-case project prefix, a dash and a number, as in @FOO-412@.
isTicket :: Text -> Bool
isTicket w =
  let (before, after) = T.breakOn "-" w
      digits = T.drop 1 after
   in T.length before >= 2
        && T.all isUpper before
        && not (T.null digits)
        && T.all isDigit digits

-- | Words, but keeping a dash inside a word so a ticket reference stays one
-- token.
tokens :: Text -> [Text]
tokens = T.split (\c -> not (isAlphaNum c || c == '_' || c == '-'))
