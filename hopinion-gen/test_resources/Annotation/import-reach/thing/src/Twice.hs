module Twice where

-- [allow:HsNoFilePath] Two imports of one module share a scope, so this
-- suppression reaches the second import too, and is reported for it.
import System.FilePath (takeExtension)
import qualified System.FilePath as FP

extensionOf :: String -> String
extensionOf = takeExtension

joined :: String -> String -> String
joined = (FP.</>)
