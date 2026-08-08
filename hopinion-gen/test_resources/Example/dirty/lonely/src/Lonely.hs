module Lonely where

data Orphan = Orphan

-- A package with no gen package has nowhere to put the test, which the project
-- layer must abstain on rather than report.
instance GenValid Orphan
