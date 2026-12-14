{-# LANGUAGE TemplateHaskell #-}

module Thing.Spliced where

import Data.Aeson.TH (defaultOptions, deriveJSON)

data Spliced = Spliced

-- A top-level splice needs no dollar, and generates both instances all the
-- same.
deriveJSON defaultOptions ''Spliced
