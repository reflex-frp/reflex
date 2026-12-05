{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeFamilies #-}
-- The instance for NFData (TVar a) is an orphan, but necessary here
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Main where

import Control.Concurrent.STM
import Control.DeepSeq
import Control.Exception (evaluate)
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Identity
import Control.Monad.Primitive (touch)
import Criterion.Main
import Data.Dependent.Map (DMap)
import qualified Data.Dependent.Map as DMap
import Data.Dependent.Sum
import Data.Functor.Misc
import Data.IORef
import Data.Traversable (for)

import Reflex
import Reflex.Host.Class

main :: IO ()
main =
  defaultMain
    [bgroup "micro" micros]

instance NFData (TVar a) where
  rnf x = seq x ()

newtype WHNF a = WHNF a
instance NFData (WHNF a) where
  rnf (WHNF a) = seq a ()

withSetup :: NFData b => String -> SpiderHost Global a -> (a -> SpiderHost Global b) -> Benchmark
withSetup name setup action = env (WHNF <$> runSpiderHost setup) $ \ ~(WHNF a) ->
  bench name . nfIO $ runSpiderHost (action a)

withSetupWHNF :: String -> SpiderHost Global a -> (a -> SpiderHost Global b) -> Benchmark
withSetupWHNF name setup action = env (WHNF <$> runSpiderHost setup) $ \ ~(WHNF a) ->
  bench name . whnfIO $ runSpiderHost (action a)

micros :: [Benchmark]
micros =
  [ bench "newIORef" $ whnfIO $ void $ newIORef ()
  , env (newIORef (42 :: Int)) (bench "readIORef" . whnfIO . readIORef)
  , bench "newTVar" $ whnfIO $ void $ newTVarIO ()
  , env (newTVarIO (42 :: Int)) (bench "readTVar" . whnfIO . readTVarIO)
  , bench "newEventWithTrigger" $
      whnfIO . void $
        runSpiderHost $
          newEventWithTrigger $
            \trigger -> return () <$ evaluate trigger
  , bench "newEventAndTrigger" $ whnfIO . void $ runSpiderHost newEventAndTrigger
  , withSetupWHNF "subscribeEvent" newEventAndTrigger $ runHostFrame . subscribeEvent . fst
  , withSetupWHNF
      "subscribeSwitch"
      ( do
          iv <- fst <$> newEventAndTrigger
          ev <- fst <$> newEventAndTrigger
          runHostFrame (hold iv ev)
      )
      (runHostFrame . subscribeEvent . switch)
  , bench "subscribeMerge(1)" $ subscribeMergeBuild 1
  , bench "subscribeMerge(100)" $ subscribeMergeBuild 100
  , bench "subscribeMerge(10000)" $ subscribeMergeBuild 10000
  , bench "runHostFrame" $ whnfIO $ runSpiderHost $ runHostFrame $ return ()
  , withSetupWHNF
      "fireEventsAndRead(single/single)"
      (newEventAndTrigger >>= subscribePair)
      (\(subd, trigger) -> fireAndRead trigger (42 :: Int) subd)
  , withSetupWHNF
      "fireEventsOnly"
      (newEventAndTrigger >>= subscribePair)
      (\(_, trigger) -> fireEvents [trigger :=> Identity (42 :: Int)])
  , withSetupWHNF
      "fireEventsAndRead(head/merge1)"
      (setupMerge 1 >>= subscribePair)
      (\(subd, triggers) -> fireAndRead (firstTrigger triggers) (42 :: Int) subd)
  , withSetupWHNF
      "fireEventsAndRead(head/merge100)"
      (setupMerge 100 >>= subscribePair)
      (\(subd, triggers) -> fireAndRead (firstTrigger triggers) (42 :: Int) subd)
  , withSetupWHNF
      "fireEventsAndRead(head/merge10000)"
      (setupMerge 10000 >>= subscribePair)
      (\(subd, triggers) -> fireAndRead (firstTrigger triggers) (42 :: Int) subd)
  , withSetupWHNF
      "fireEventsOnly(head/merge100)"
      (setupMerge 100 >>= subscribePair)
      (\(_, triggers) -> fireEvents [firstTrigger triggers :=> Identity (42 :: Int)])
  , withSetupWHNF
      "fireEventsAndRead(head/fan10000)"
      (setupFan 10000)
      ( \(firstKeyHandle, otherKeyHandles, firstKeyTrigger) -> do
          firstKeyOccurrence <- fireAndRead firstKeyTrigger (42 :: Int) firstKeyHandle
          -- Collecting the other keys' handles would tear their keys down and
          -- shrink the root's DMap.
          liftIO (touch otherKeyHandles)
          pure firstKeyOccurrence
      )
  , withSetupWHNF "hold" newEventAndTrigger $ \(ev, _) -> runHostFrame (hold (42 :: Int) ev)
  , withSetupWHNF "sample" (newEventAndTrigger >>= runHostFrame . hold (42 :: Int) . fst) (runHostFrame . sample)
  , withSetupWHNF "headE" newEventAndTrigger $ \(ev, _) -> runHostFrame (headE ev)
  , withSetupWHNF "subscribeHeadE" (newEventAndTrigger >>= runHostFrame . headE . fst) (runHostFrame . subscribeEvent)
  ]

setupMerge
  :: Int
  -> SpiderHost
       Global
       ( Event (SpiderTimeline Global) (DMap (Const2 Int a) Identity)
       , [EventTrigger Spider a]
       )
setupMerge num = do
  (evs, triggers) <- unzip <$> replicateM num newEventAndTrigger
  let !m = DMap.fromList [Const2 i :=> v | (i, v) <- zip [0 ..] evs]
  pure (merge m, triggers)

firstTrigger :: [trigger] -> trigger
firstTrigger (trigger : _) = trigger
firstTrigger [] = error "firstTrigger: setupMerge created no events"

setupFan
  :: Int
  -> SpiderHost
       Global
       ( EventHandle (SpiderTimeline Global) Int
       , [EventHandle (SpiderTimeline Global) Int]
       , EventTrigger Spider Int
       )
setupFan numKeys = do
  (selector :: EventSelector (SpiderTimeline Global) (Const2 Int Int), triggers) <-
    newFanEventWithTrigger $ \_ _ -> pure (pure ())
  (firstKeyHandle, otherKeyHandles) <- runHostFrame $ do
    firstKeyHandle <- subscribeEvent (select selector (Const2 0))
    otherKeyHandles <- for [1 .. numKeys - 1] $ \i -> subscribeEvent (select selector (Const2 i))
    pure (firstKeyHandle, otherKeyHandles)
  pure (firstKeyHandle, otherKeyHandles, selectTrigger triggers (Const2 0))

subscribeMergeBuild :: Int -> Benchmarkable
subscribeMergeBuild n = perRunEnv (WHNF . fst <$> runSpiderHost (setupMerge n)) $
  \(WHNF ev) -> WHNF <$> runSpiderHost (runHostFrame (subscribeEvent ev))

subscribePair :: (Event (SpiderTimeline Global) a, b) -> SpiderHost Global (EventHandle (SpiderTimeline Global) a, b)
subscribePair (ev, b) = (,b) <$> runHostFrame (subscribeEvent ev)

fireAndRead
  :: EventTrigger (SpiderTimeline Global) a
  -> a
  -> EventHandle (SpiderTimeline Global) b
  -> SpiderHost Global (Maybe b)
fireAndRead trigger val subd =
  fireEventsAndRead [trigger :=> Identity val] $ readEvent subd >>= sequence
