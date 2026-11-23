module Bad where

import qualified Data.ByteString.Lazy as LB
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text.Lazy as TL

-- An id, a name and a count, each one the type it names and nothing more.
type UserId = Text

type UserName = String

type RetryCount = Int

-- Qualified, and lazy, are the same scalars under another spelling.
type Body = LB.ByteString

type Comment = TL.Text

-- String spelled out is still String.
type Path = [Char]

-- Parentheses do not make a type compound.
type Price = (Double)

type Offset = Int64

type Total = Integer

type Byte = Word

-- Named for a failure, but not prose, so the error rule says nothing about it.
type ExitError = Int
