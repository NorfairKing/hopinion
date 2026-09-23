module Fixture where

-- | Keep the encoder and the decoder in sync.
encode :: Int -> Int
encode = id

-- The row this writes and the one the reader expects change together.
writeRow :: Int -> Int
writeRow = id
