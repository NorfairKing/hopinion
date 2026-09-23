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

-- Returns once the replica is in sync, which is a state this waits for rather
-- than a coupling anybody has to maintain.
await :: Int -> Int
await = id

-- Keep this one simple. Two rows in lockstep would be a state the reader
-- happens to observe, and nothing here asks for it.
simple :: Int -> Int
simple = id

-- A comment that describes this function the way any comment does, and couples
-- it to nothing.
plain :: Int -> Int
plain = id
