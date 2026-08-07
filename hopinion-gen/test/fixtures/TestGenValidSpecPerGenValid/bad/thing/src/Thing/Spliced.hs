{-# LANGUAGE TemplateHaskell #-}

module Thing.Spliced where

import Language.Haskell.TH

-- The engine cannot see what this generates, so it abstains for this module.
data Generated = Generated

instance GenValid Generated

$(pure [])
