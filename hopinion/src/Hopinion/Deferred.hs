{-# LANGUAGE LambdaCase #-}

-- | An action that has not been run yet, and is run at most once.
--
-- For work that is expensive, might not be wanted, and might be wanted by
-- several things at once: whoever wants it demands it, whoever does not costs
-- nothing, and the second demand costs nothing either.
--
-- This is what a lazy value would be if the work were pure. It is not, so it is
-- this rather than 'System.IO.Unsafe.unsafeInterleaveIO': the effect happens
-- where it is demanded, in the order the demands happen, and nothing has to
-- reason about when a thunk is forced.
module Hopinion.Deferred
  ( Deferred,
    defer,
    demand,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)

-- | The action, until it has run, and then what it produced.
newtype Deferred a = Deferred (MVar (Either (IO a) a))

defer :: IO a -> IO (Deferred a)
defer act = Deferred <$> newMVar (Left act)

-- | Run it if it has not run, and hand back what it produced.
--
-- An 'MVar' rather than an 'Data.IORef.IORef' so that two demands at once wait
-- for one run rather than racing into two. It is held for the duration of the
-- run, which is what makes that true and is also why a deferred action must not
-- demand itself.
demand :: Deferred a -> IO a
demand (Deferred var) =
  modifyMVar var $ \case
    Right done -> pure (Right done, done)
    Left act -> do
      done <- act
      pure (Right done, done)
