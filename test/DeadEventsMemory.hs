{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-full-laziness #-}

-- | Checks that a subscribed merge doesn't keep parents that have died. Merges
-- over parents that can still occur are the control.
module Main where

import Control.Concurrent (threadDelay)
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Primitive (touch)
import Data.Dependent.Sum ((==>))
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import qualified Data.Map as Map
import GHC.Stats
import System.Exit (exitFailure)
import System.Mem (performMajorGC)
import Text.Printf (printf)

import Reflex
import Reflex.Host.Class

type T = SpiderTimeline Global

parentCount :: Int
parentCount = 20000

-- | Below this, a graph of 'parentCount' parents has been collected.
maxBytesPerDeadParent :: Integer
maxBytesPerDeadParent = 10

-- | Above this, the subscription keeps the graph of a control alive.
minBytesPerLiveParent :: Integer
minBytesPerLiveParent = 300

liveBytes :: IO Integer
liveBytes = do
  performMajorGC
  fromIntegral . gcdetails_live_bytes . gc <$> getRTSStats

-- | Root retirement runs from the finalizers of collected triggers, and
-- the next frame applies it.
collectWithFinalizers :: SpiderHost Global ()
collectWithFinalizers = replicateM_ 3 $ do
  liftIO performMajorGC
  liftIO $ threadDelay 1000
  fireEvents []

retainedBytes :: SpiderHost Global (Event T a, [EventTrigger T Word]) -> IO Integer
retainedBytes build = runSpiderHost $ do
  (merged, triggers) <- build
  handle <- runHostFrame $ subscribeEvent merged
  replicateM_ 2 $ fireEvents (map (==> 1) triggers)
  collectWithFinalizers
  bytes <- liftIO liveBytes
  liftIO $ touch handle
  pure bytes

newParents :: SpiderHost Global [(Int, Event T Word, EventTrigger T Word)]
newParents = forM [0 .. parentCount - 1] $ \key -> do
  (parent, trigger) <- newEventAndTrigger
  pure (key, parent, trigger)

triggersOf :: [(Int, Event T Word, EventTrigger T Word)] -> [EventTrigger T Word]
triggersOf parents = [trigger | (_, _, trigger) <- parents]

liveMerge :: SpiderHost Global (Event T (IntMap Word), [EventTrigger T Word])
liveMerge = do
  parents <- newParents
  pure (mergeInt (IntMap.fromList [(key, parent) | (key, parent, _) <- parents]), triggersOf parents)

neverMerge :: SpiderHost Global (Event T (IntMap Word), [EventTrigger T Word])
neverMerge = pure (mergeInt (IntMap.fromList [(key, never) | key <- [0 .. parentCount - 1]]), [])

headEMerge :: SpiderHost Global (Event T (IntMap Word), [EventTrigger T Word])
headEMerge = do
  parents <- newParents
  merged <- runHostFrame $ do
    firstOccurrences <- forM parents $ \(key, parent, _) -> (,) key <$> headE parent
    pure $ mergeInt (IntMap.fromList firstOccurrences)
  pure (merged, triggersOf parents)

switchToNeverMerge :: SpiderHost Global (Event T (NonEmpty Word), [EventTrigger T Word])
switchToNeverMerge = do
  parents <- newParents
  merged <- runHostFrame $ do
    switches <- forM parents $ \(_, parent, _) -> do
      stop <- headE parent
      switchDyn <$> holdDyn parent (never <$ stop)
    pure (mergeList switches)
  pure (merged, triggersOf parents)

takeWhileEMerge :: SpiderHost Global (Event T (IntMap Word), [EventTrigger T Word])
takeWhileEMerge = do
  parents <- newParents
  merged <- runHostFrame $ do
    kept <- forM parents $ \(key, parent, _) -> (,) key <$> takeWhileE (< 1) parent
    pure $ mergeInt (IntMap.fromList kept)
  pure (merged, triggersOf parents)

-- | EventWriterT merges what it's told, so a long-lived writer that is told
-- 'headE's mustn't keep them after they occur.
eventWriterOfHeadEs :: SpiderHost Global (Event T (), [EventTrigger T Word])
eventWriterOfHeadEs = do
  parents <- newParents
  (_, told) <- runHostFrame $
    runEventWriterT $
      forM_ parents $ \(_, parent, _) -> do
        firstOccurrence <- headE parent
        tellEvent (void firstOccurrence)
  pure (told, triggersOf parents)

liveMergeMap :: SpiderHost Global (Event T (Map Int Word), [EventTrigger T Word])
liveMergeMap = do
  parents <- newParents
  pure (mergeMap (Map.fromList [(key, parent) | (key, parent, _) <- parents]), triggersOf parents)

neverMergeMap :: SpiderHost Global (Event T (Map Int Word), [EventTrigger T Word])
neverMergeMap = pure (mergeMap (Map.fromList [(key, never) | key <- [0 .. parentCount - 1]]), [])

switchToNeverMergeMap :: SpiderHost Global (Event T (Map Int Word), [EventTrigger T Word])
switchToNeverMergeMap = do
  parents <- newParents
  merged <- runHostFrame $ do
    switches <- forM parents $ \(key, parent, _) -> do
      stop <- headE parent
      (,) key . switchDyn <$> holdDyn parent (never <$ stop)
    pure (mergeMap (Map.fromList switches))
  pure (merged, triggersOf parents)

data Expectation = ParentsHaveDied | ParentsCanOccur

main :: IO ()
main = do
  enabled <- getRTSStatsEnabled
  unless enabled $ do
    putStrLn "Failed: run with +RTS -T"
    exitFailure

  runSpiderHost collectWithFinalizers
  emptyHostBytes <- liveBytes
  let measure :: String -> Expectation -> SpiderHost Global (Event T a, [EventTrigger T Word]) -> IO Bool
      measure name expectation build = do
        runSpiderHost collectWithFinalizers
        total <- retainedBytes build
        let bytesPerParent = max 0 (total - emptyHostBytes) `div` fromIntegral parentCount
            passed = case expectation of
              ParentsHaveDied -> bytesPerParent < maxBytesPerDeadParent
              ParentsCanOccur -> bytesPerParent > minBytesPerLiveParent
        printf "  %-34s %5d B/parent  %s\n" name bytesPerParent (if passed then "ok" else "FAILED")
        pure passed

  printf "Live heap per parent, %d parents per merge:\n" parentCount
  scenariosPassed <-
    sequence
      [ measure "mergeInt over events that can occur" ParentsCanOccur liveMerge
      , measure "mergeInt over never" ParentsHaveDied neverMerge
      , measure "mergeInt over headE" ParentsHaveDied headEMerge
      , measure "mergeList over switches to never" ParentsHaveDied switchToNeverMerge
      , measure "mergeInt over takeWhileE" ParentsHaveDied takeWhileEMerge
      , measure "EventWriterT told headEs" ParentsHaveDied eventWriterOfHeadEs
      , measure "mergeMap over events that can occur" ParentsCanOccur liveMergeMap
      , measure "mergeMap over never" ParentsHaveDied neverMergeMap
      , measure "mergeMap over switches to never" ParentsHaveDied switchToNeverMergeMap
      ]
  unless (and scenariosPassed) exitFailure
