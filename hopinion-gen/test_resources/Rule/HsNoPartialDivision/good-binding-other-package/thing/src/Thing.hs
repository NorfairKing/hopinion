module Thing where

import Limits (payloadSizeLimit)
import Units (mib)

payloads :: Int -> Int
payloads n = n `div` payloadSizeLimit

-- The other package has a module of this name too, and this package's is the
-- one in scope.
mibs :: Int -> Int
mibs n = n `div` mib
