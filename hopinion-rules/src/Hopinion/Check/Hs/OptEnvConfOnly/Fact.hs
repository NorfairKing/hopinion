module Hopinion.Check.Hs.OptEnvConfOnly.Fact
  ( VariableFact (..),
  )
where

import Data.Text (Text)
import Hopinion.Facts.Place

-- | A variable the module's code uses, by its name without the qualifier, so
-- that @Env.getArgs@ and @getArgs@ are the same name.
--
-- By name rather than by what it resolves to, because a module rule only has
-- the parse tree, and a function of the project's own that shares a name with
-- one of the environment's is rare enough to suppress where it happens.
data VariableFact = VariableFact
  { variableFactName :: !Text,
    variableFactSpan :: !Span,
    variableFactScope :: !ScopeKey
  }
