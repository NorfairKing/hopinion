module Fixture where

-- [check] Keep the encoder and the decoder in sync.
encode :: Int -> Int
encode = id

-- [check:all src/Writer/**] The reader and the writer change together.
readRow :: Int -> Int
readRow = id
