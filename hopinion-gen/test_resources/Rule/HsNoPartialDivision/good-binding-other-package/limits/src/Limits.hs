module Limits (payloadSizeLimit) where

import Units (mib)

payloadSizeLimit :: Int
payloadSizeLimit = 25 * mib
