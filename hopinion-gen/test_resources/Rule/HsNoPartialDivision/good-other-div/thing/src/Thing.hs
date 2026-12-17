module Thing where

import qualified Html
import Prelude hiding (mod)

page :: String -> String
page body = Html.div [body]

nested :: [String] -> String
nested = foldr (\c acc -> Html.div [c, acc]) ""

-- A function of this module that happens to be called mod.
mod :: String -> String -> String
mod a b = a ++ b

joined :: String -> String -> String
joined a b = a `mod` b
