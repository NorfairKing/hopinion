-- | The rule set the specs run with.
--
-- In the gen package because the test suite wants it and the tool does not.
module Hopinion.Rule.Gen (shippedRules) where

import Data.Either (fromRight)
import Hopinion.Rule (RuleSet, emptyRuleSet, ruleSet)
import Hopinion.Rule.Registry (builtinRules)

-- | The shipped rules as a set, for the specs that run the tool.
--
-- Empty when they are not a set, which no run can reach: it is a mistake in
-- this list rather than in anything a run reads. What keeps that fallback from
-- being a suite that passes over no rules is that .Hopinion.RuleSpec. asserts
-- this set is the rules that ship.
shippedRules :: RuleSet
shippedRules = fromRight emptyRuleSet (ruleSet builtinRules [])
