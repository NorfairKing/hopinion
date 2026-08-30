-- | The rule set the specs run with.
--
-- In the gen package because the test suite wants it and the tool does not.
module Hopinion.Rule.Gen (shippedRules) where

import Hopinion.Rule (RuleSet, emptyRuleSet)
import Hopinion.Rule.Registry (builtinRuleSet)

-- | The shipped rules as a set, for the specs that run the tool.
--
-- Nothing, when they are not a set: a run with no rules reports nothing and
-- says so, and 'Hopinion.RuleSpec' is where the reason is asked for and named,
-- so the suite says which rules clash rather than failing everywhere at once
-- with nothing to read.
shippedRules :: RuleSet
shippedRules = case builtinRuleSet of
  Right rs -> rs
  Left _ -> emptyRuleSet
