module BadOwnFunction where

import Data.Text (Text)
import qualified Data.Text as T
import Prelude hiding (show)

newtype Foo = Foo Int

-- A function of the project's own by the same name is reported too: which
-- function a name refers to takes the compiler.
show :: Foo -> Text
show (Foo n) = T.replicate n (T.pack "x")

describe :: Foo -> Text
describe foo = show foo
