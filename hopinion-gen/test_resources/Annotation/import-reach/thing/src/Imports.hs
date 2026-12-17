module Imports where

-- [allow:HsNoFilePath] This suppression reaches the import below it and no
-- further, so the import after that is still reported.
import System.Directory (listDirectory)
import System.FilePath (takeExtension)

entries :: String -> IO [String]
entries = listDirectory

extensionOf :: String -> String
extensionOf = takeExtension
