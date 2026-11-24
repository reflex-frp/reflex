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
  , bench "newEventWithTriggerRef" $ whnfIO . void $ runSpiderHost newEventWithTriggerRef
  , withSetupWHNF "subscribeEvent" newEventWithTriggerRef $ runHostFrame . subscribeEvent . fst
  , withSetupWHNF
      "subscribeSwitch"
      ( do
          iv <- fst <$> newEventWithTriggerRef
          ev <- fst <$> newEventWithTriggerRef
          runHostFrame (hold iv ev)
      )
      (runHostFrame . subscribeEvent . switch)
  , bench "subscribeMerge(1)" $ subscribeMergeBuild 1
  , bench "subscribeMerge(100)" $ subscribeMergeBuild 100
  , bench "subscribeMerge(10000)" $ subscribeMergeBuild 10000
  , bench "runHostFrame" $ whnfIO $ runSpiderHost $ runHostFrame $ return ()
  , withSetupWHNF
      "fireEventsAndRead(single/single)"
      (newEventWithTriggerRef >>= subscribePair)
      (\(subd, trigger) -> fireAndRead trigger (42 :: Int) subd)
  , withSetupWHNF
      "fireEventsOnly"
      (newEventWithTriggerRef >>= subscribePair)
      ( \(_, trigger) -> do
          Just key <- liftIO (readIORef trigger)
          fireEvents [key :=> Identity (42 :: Int)]
      )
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
      ( \(_, triggers) -> do
          Just key <- liftIO (readIORef (firstTrigger triggers))
          fireEvents [key :=> Identity (42 :: Int)]
      )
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
  , withSetupWHNF "hold" newEventWithTriggerRef $ \(ev, _) -> runHostFrame (hold (42 :: Int) ev)
  , withSetupWHNF "sample" (newEventWithTriggerRef >>= runHostFrame . hold (42 :: Int) . fst) (runHostFrame . sample)
  , withSetupWHNF "headE" newEventWithTriggerRef $ \(ev, _) -> runHostFrame (headE ev)
  , withSetupWHNF "subscribeHeadE" (newEventWithTriggerRef >>= runHostFrame . headE . fst) (runHostFrame . subscribeEvent)
  ]

setupMerge
  :: Int
  -> SpiderHost
       Global
       ( Event (SpiderTimeline Global) (DMap (Const2 Int a) Identity)
       , [IORef (Maybe (EventTrigger Spider a))]
       )
setupMerge num = do
  (evs, triggers) <- unzip <$> replicateM num newEventWithTriggerRef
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
       , IORef (Maybe (EventTrigger Spider Int))
       )
setupFan numKeys = do
  firstKeyTrigger <- liftIO (newIORef Nothing)
  (selector :: EventSelector (SpiderTimeline Global) (Const2 Int Int)) <-
    newFanEventWithTrigger $ \(Const2 i) trigger -> do
      when (i == 0) $ writeIORef firstKeyTrigger (Just trigger)
      pure (pure ())
  runHostFrame $ do
    firstKeyHandle <- subscribeEvent (select selector (Const2 0))
    otherKeyHandles <- for [1 .. numKeys - 1] $ \i -> subscribeEvent (select selector (Const2 i))
    pure (firstKeyHandle, otherKeyHandles, firstKeyTrigger)

subscribeMergeBuild :: Int -> Benchmarkable
subscribeMergeBuild n = perRunEnv (WHNF . fst <$> runSpiderHost (setupMerge n)) $
  \(WHNF ev) -> WHNF <$> runSpiderHost (runHostFrame (subscribeEvent ev))

subscribePair :: (Event (SpiderTimeline Global) a, b) -> SpiderHost Global (EventHandle (SpiderTimeline Global) a, b)
subscribePair (ev, b) = (,b) <$> runHostFrame (subscribeEvent ev)

fireAndRead
  :: IORef (Maybe (EventTrigger (SpiderTimeline Global) a))
  -> a
  -> EventHandle (SpiderTimeline Global) b
  -> SpiderHost Global (Maybe b)
fireAndRead trigger val subd = do
  Just key <- liftIO (readIORef trigger)
  fireEventsAndRead [key :=> Identity val] $ readEvent subd >>= sequence
