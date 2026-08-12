module Thing where

-- TODO a bare marker, which is the module-level finding.
data Widget = Widget

-- A generator outside a -gen package, which is the package-level finding, and
-- an obligation the gen package's test suite does not meet, which is the
-- project-level one.
instance GenValid Widget
