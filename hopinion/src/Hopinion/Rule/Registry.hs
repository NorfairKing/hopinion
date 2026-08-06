{-# LANGUAGE LambdaCase #-}

-- | The one central registration point. A @LambdaCase@ over the closed enum
-- keeps it to one line per rule while making completeness a compile-time
-- property, which is what keeps 'Hopinion.Rule.ruleLevel' total.
module Hopinion.Rule.Registry
  ( ruleFor,
    allRules,
    rulesAtLevel,
  )
where

import qualified Hopinion.Check.Comment.BareTodo as BareTodo
import qualified Hopinion.Check.Package.GenValidInGenPackage as GenValidInGenPackage
import qualified Hopinion.Check.Project.GenValidSpecPerGenValid as GenValidSpecPerGenValid
import Hopinion.Rule
import Hopinion.Rule.Id

ruleFor :: RuleId -> Rule
ruleFor = \case
  CommentBareTodo -> BareTodo.rule
  HsGenValidInGenPackage -> GenValidInGenPackage.rule
  TestGenValidSpecPerGenValid -> GenValidSpecPerGenValid.rule

allRules :: [Rule]
allRules = map ruleFor allRuleIds

rulesAtLevel :: Level -> [Rule]
rulesAtLevel l = [r | r <- allRules, ruleLevel r == l]
