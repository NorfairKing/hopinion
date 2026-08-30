-- | The rules this tool ships with.
--
-- A list rather than a lookup over a closed enum. The enum made registry
-- completeness a compile-time property, which was worth having right up until a
-- repository needed to add a rule the enum could not name: a closed set of ids
-- and an open set of rules cannot both be true, and it is the ids that a
-- suppression writes down, so it is the ids that had to give. What replaces the
-- compiler here is 'Hopinion.Rule.ruleSet', which refuses a set with two rules
-- by one name, and the resource-directory test, which refuses a rule with
-- nothing to run over.
--
-- Adding a rule is still one line in one place, and it is this list.
module Hopinion.Rule.Registry (builtinRules, builtinRuleSet) where

import Data.Text (Text)
import qualified Hopinion.Check.Comment.BareTodo as BareTodo
import qualified Hopinion.Check.Package.GenValidInGenPackage as GenValidInGenPackage
import qualified Hopinion.Check.Project.GenValidSpecPerGenValid as GenValidSpecPerGenValid
import Hopinion.Rule (Rule, RuleSet, ruleSet)

builtinRules :: [Rule]
builtinRules =
  [ BareTodo.rule,
    GenValidInGenPackage.rule,
    GenValidSpecPerGenValid.rule
  ]

-- | The shipped rules as a set.
--
-- Still built through 'ruleSet', because that is where two rules with one id
-- and an id that is not one are refused, and the rules that ship are held to
-- both like anybody else's. It cannot fail for a reason a caller could fix, so
-- the failure is this repository's own and 'Hopinion.RuleSpec' is what asks.
builtinRuleSet :: Either Text RuleSet
builtinRuleSet = ruleSet builtinRules []
