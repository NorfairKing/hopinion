module Fixture where

-- | Keep the encoder and the decoder in sync.
encode :: Int -> Int
encode = id

-- The counterpart of this lives in the writer.
readRow :: Int -> Int
readRow = id
