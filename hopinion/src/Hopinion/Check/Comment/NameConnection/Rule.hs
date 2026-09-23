{-# LANGUAGE OverloadedStrings #-}

module Hopinion.Check.Comment.NameConnection.Rule (rule) where

import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Hopinion.Check.Comment.Connection
import Hopinion.Check.Comment.Name (markedNames)
import Hopinion.Comment
import Hopinion.Facts.Decl
import Hopinion.Facts.Module
import Hopinion.Facts.Name
import Hopinion.Facts.Occurrence
import Hopinion.Rule
import Hopinion.Rule.Id

rule :: Rule
rule =
  Rule
    { ruleId = RuleId "CommentNameConnection",
      ruleText = "A comment naming a definition this code does not use carries a tag.",
      ruleWhy =
        "A name in prose is a reference nothing checks. Where the code beside it\
        \ uses that name, the reference moves with the code and cannot go stale\
        \ on its own. Where it does not, the comment points at a definition that\
        \ is free to be renamed, moved or deleted without anything here\
        \ noticing. Write [tag:Name] here and [ref:Name] there, or\
        \ [check:tag Name] and [check:ref Name].",
      ruleImpl = ModuleRule (FromSource check)
    }

check :: ModuleContext -> CheckResult
check mf =
  let connected = scopesWithAConnection mf
      scopeOf = scopeOfComment (moduleContextRef mf)
      declared = declaredHere mf
   in findingsResult
        [ Finding
            { findingRule = ruleId rule,
              findingScope = scopeOf cf,
              findingSpan = commentFactSpan cf,
              findingMessage = T.concat ["A comment names ", name, ", which the code it is on does not use."]
            }
        | cf <- moduleContextComments mf,
          commentFactStyle cf /= StylePragma,
          not (S.member (scopeOf cf) connected),
          name <- take 1 (danglingNames mf declared cf)
        ]

-- | The names this module declares, which is as far as this rule reaches.
--
-- A definition somewhere else is one a module-local check cannot follow, and a
-- comment naming an imported type is how a great deal of good Haddock is
-- written. So the question is narrowed to two definitions in one file, which is
-- the case a reader can act on without a name table and the case a tag and a
-- ref were made for.
declaredHere :: ModuleContext -> Set Text
declaredHere mf = S.fromList (map (declNameText . declFactName) (moduleContextDecls mf))

-- | The names a comment marks as code, that this module declares, and that the
-- code the comment is on does not itself use.
danglingNames :: ModuleContext -> Set Text -> CommentFact -> [Text]
danglingNames mf declared cf =
  let scope = scopeOfComment (moduleContextRef mf) cf
      used =
        S.fromList
          [ nameFactText nf
          | nf <- moduleContextNames mf,
            nameFactScope nf == scope
          ]
   in [ name
      | name <- markedNames (commentFactText cf),
        S.member name declared,
        not (S.member name used)
      ]
