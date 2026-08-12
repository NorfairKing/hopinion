module Hopinion.DeferredSpec (spec) where

import Control.Monad (replicateM)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Hopinion.Deferred
import Test.Syd

-- | Both halves of what a deferred action promises, and both are invisible from
-- outside: something that ran when it should not have, and something that ran
-- twice, produce exactly the answers something correct produces. So they are
-- counted here rather than watched for anywhere else.
spec :: Spec
spec = describe "demand" $ do
  it "does not run the action until it is demanded" $ do
    runs <- newIORef (0 :: Int)
    _ <- defer (atomicModifyIORef' runs (\n -> (n + 1, ())))
    readIORef runs `shouldReturn` 0

  it "runs the action once however often it is demanded" $ do
    runs <- newIORef (0 :: Int)
    deferred <- defer (atomicModifyIORef' runs (\n -> (n + 1, n)))
    answers <- replicateM 5 (demand deferred)
    readIORef runs `shouldReturn` 1
    answers `shouldBe` replicate 5 0
