module Fixture where

-- | Encode a message.
--
-- [tag:WireFormat] Keep the encoder and the decoder in sync.
encode :: Int -> Int
encode = id

-- | Decode a message.
--
-- [ref:WireFormat]
decode :: Int -> Int
decode = id

-- [check:tag TableShape] The reader and the writer change together.
readRow :: Int -> Int
readRow = id

-- [check:ref TableShape]
writeRow :: Int -> Int
writeRow = id

-- A comment that describes this function the same way any comment does, and
-- couples it to nothing.
plain :: Int -> Int
plain = id
