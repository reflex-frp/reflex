{-# LANGUAGE LambdaCase #-}

-- | A garbage collection that the tests can wait for.
module Test.Collect
  ( collectAndSettle
  ) where

import Control.Concurrent (yield)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, tryTakeMVar)
import Control.Exception (evaluate)
import Data.IORef (newIORef, writeIORef)
import System.Mem (performMajorGC)
import System.Mem.Weak (mkWeakPtr)

-- | Run a major garbage collection, then wait until the finalizers that the
-- collection scheduled ran.
collectAndSettle :: IO ()
collectAndSettle = do
  done <- newEmptyMVar
  sentinel <- newIORef ()
  weakSentinel <- mkWeakPtr sentinel (Just (putMVar done ()))
  writeIORef sentinel ()
  performMajorGC
  let spin :: Int -> IO ()
      spin retries =
        tryTakeMVar done >>= \case
          Just () -> pure ()
          Nothing
            | retries <= 0 -> putStrLn "  warning: sentinel finalizer did not run"
            | otherwise -> yield >> performMajorGC >> spin (retries - 1)
  spin 1000
  -- Keep the weak pointer itself reachable until this point, so that its
  -- finalizer can still run.
  _ <- evaluate weakSentinel
  pure ()
