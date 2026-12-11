module Fixture where

-- Directly above an import.
import Data.Char (toUpper)

-- Above an import, with a blank line between.

import Data.List (sort)

-- Directly above the first declaration after the imports.
shout :: String -> String
shout = sort . map toUpper
