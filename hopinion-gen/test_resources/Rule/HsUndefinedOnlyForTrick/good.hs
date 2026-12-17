{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RecursiveDo #-}

module Good where

import Prelude
import qualified Prelude as P

data Configuration = Configuration Int Bool String

data Pair = Int :*: Int

data Unit = Unit

-- The trick in a let expression.
describe :: Configuration -> String
describe (Configuration n b s) =
  let Configuration _ _ _ = undefined
   in concat [show n, show b, s]

-- The trick in a let statement of a do-block.
printConfiguration :: Configuration -> IO ()
printConfiguration (Configuration n b s) = do
  let Configuration _ _ _ = undefined
  print n
  print b
  putStrLn s

-- In parentheses, with a type signature on the right-hand side.
describeAgain :: Configuration -> String
describeAgain (Configuration n _ _) =
  let (Configuration _ _ _) = (undefined :: Configuration)
   in show n

-- An infix constructor.
total :: Pair -> Int
total (a :*: b) =
  let _ :*: _ = undefined
   in a + b

-- A constructor without fields, which a field added later breaks as well.
unit :: Unit -> ()
unit Unit =
  let Unit = undefined
   in ()

-- In an mdo block.
printRecursively :: Configuration -> IO ()
printRecursively (Configuration n _ _) = mdo
  let Configuration _ _ _ = undefined
  print n

-- In a rec block.
printInARecBlock :: Configuration -> IO ()
printInARecBlock (Configuration n _ _) = do
  rec let Configuration _ _ _ = undefined
  print n

-- In a qualified do-block.
printQualified :: Configuration -> IO ()
printQualified (Configuration n _ _) = P.do
  let Configuration _ _ _ = undefined
  print n

-- Qualified.
describeQualified :: Configuration -> String
describeQualified (Configuration n _ _) =
  let Configuration _ _ _ = P.undefined
   in show n
