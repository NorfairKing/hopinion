module Thing where

-- TODO this one is left alone.
-- [allow:CommentBareTodo] Kept as an example of a suppressed comment finding.
loose :: Int
loose = 1

newtype Secret = Secret String

-- TODO the comment above the suppression is part of what it is about.
-- [allow:HsNoCustomShowRead] The whole point of this instance is to not print
-- the secret, which haskell-style.md allows. A reason runs to the end of its
-- comment.
--
-- [allow:CommentBareTodo] Two rules at one site means two suppressions,
-- because the reasons differ.
instance Show Secret where
  show _ = "<secret>"
