module Data.Map.Extra (foldl) where

import Data.Map (Map)
import qualified Data.Map as Map
import Prelude hiding (foldl)

foldl :: (a -> b -> a) -> a -> Map k b -> a
foldl = Map.foldl'
