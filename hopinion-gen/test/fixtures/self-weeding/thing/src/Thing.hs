module Thing where

-- TODO one bare marker, answered by exactly one of the two below.
-- [ok:comment/bare-todo] The one that answers for it.
-- [ok:comment/bare-todo] Redundant, and reported as suppressing nothing.
covered :: Int
covered = 1

-- [ok:comment/bare-todo] There is nothing here to suppress.
pointless :: Int
pointless = 2

-- [ok:hs/no-such-rule] Names a rule that does not exist.
renamed :: Int
renamed = 3

-- [ok:comment/bare-todo]
silent :: Int
silent = 4

-- [ok] Does not name a rule at all.
bare :: Int
bare = 5
