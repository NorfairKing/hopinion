module Html (div) where

import Prelude hiding (div)

-- An HTML combinator, which is not integer division.
div :: [String] -> String
div children = concat ("<div>" : children ++ ["</div>"])
