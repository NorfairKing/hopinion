module Imports where

-- [allow:HsNoFilePath] This suppression reaches the import below it and no
-- further, so the import after that is still reported.
import System.Directory (doesFileExist)
import System.FilePath (takeExtension)

exists :: String -> IO Bool
exists = doesFileExist

extensionOf :: String -> String
extensionOf = takeExtension
