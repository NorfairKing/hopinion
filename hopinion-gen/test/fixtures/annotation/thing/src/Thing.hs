module Thing where

-- TODO this one is left alone.
-- [ok:comment/bare-todo] Kept as an example of a suppressed comment finding.
loose :: Int
loose = 1

data Internal = Internal

-- [ok:test/genvalidspec-per-genvalid] This never crosses a process boundary, so
-- there is nothing worth generating.
-- [ok:hs/genvalid-in-gen-package] Two rules at one site means two annotations,
-- because the reasons differ. This one is here to keep the fixture honest.
instance GenValid Internal
