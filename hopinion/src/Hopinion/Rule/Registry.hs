-- | The rules this tool ships with.
--
-- A list rather than a lookup over a closed enum. The enum made registry
-- completeness a compile-time property, which was worth having right up until a
-- repository needed to add a rule the enum could not name: a closed set of ids
-- and an open set of rules cannot both be true, and it is the ids that a
-- suppression writes down, so it is the ids that had to give. What replaces the
-- compiler here is 'Hopinion.RuleSpec', which refuses two rules by one name and
-- an id that is not one, and the resource-directory test, which refuses a rule
-- with nothing to run over.
--
-- There is no set of these here. Building one can fail, and for this list it can
-- only fail on something a test asserts rather than something a run could hit,
-- so a value carrying that failure would hand every caller a branch it cannot
-- act on.
--
-- Adding a rule is still one line in one place, and it is this list.
module Hopinion.Rule.Registry (builtinRules) where

import qualified Hopinion.Check.Comment.BareTodo as BareTodo
import qualified Hopinion.Check.Hs.NoCustomShowRead as NoCustomShowRead
import qualified Hopinion.Check.Hs.NoFilePath as NoFilePath
import qualified Hopinion.Check.Package.GenValidInGenPackage as GenValidInGenPackage
import qualified Hopinion.Check.Project.GenValidSpecPerGenValid as GenValidSpecPerGenValid
import Hopinion.Rule (Rule)

builtinRules :: [Rule]
builtinRules =
  [ BareTodo.rule,
    GenValidInGenPackage.rule,
    GenValidSpecPerGenValid.rule,
    NoCustomShowRead.rule,
    NoFilePath.rule
  ]
