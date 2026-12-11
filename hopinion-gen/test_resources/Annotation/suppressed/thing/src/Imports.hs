module Imports where

-- [allow:HsNoFilePath] An import is outside every declaration, and this
-- suppression reaches it all the same.
import System.FilePath (takeExtension)

extensionOf :: String -> String
extensionOf = takeExtension
