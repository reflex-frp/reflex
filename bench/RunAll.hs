{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Main where

import Control.Applicative
import Control.Arrow
import Control.Concurrent
import Control.Concurrent.STM
import Control.DeepSeq (NFData (..))
import Control.Exception
import Control.Monad
import Control.Monad.Trans
import Criterion.Main
import Criterion.Types
import Data.Bool
import Data.Function
import Data.IORef
import Data.Int
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Monoid
import Data.Time.Clock
import Debug.Trace.LocationTH
import GHC.Stats
import System.Environment
import System.IO
import System.Mem
import System.Mem.Weak
import System.Process
import Text.Read
import Unsafe.Coerce
import Prelude

import Reflex
import qualified Reflex.Bench.Focused as Focused
import Reflex.Host.Class
import Reflex.Plan.Reflex
import Reflex.Spider.Internal (SpiderEventHandle)
import Reflex.TestPlan

type MonadReflexHost' t m = (MonadReflexHost t m, MonadIORef m, MonadIORef (HostFrame t))

-- Hack to avoid the NFData constraint for EventHandle which is a synonym
newtype Ignore a = Ignore a
instance NFData (Ignore a) where
  rnf !_ = ()

instance NFData (SpiderEventHandle x a) where
  rnf !_ = ()

instance NFData (Behavior t a) where
  rnf !_ = ()

instance NFData (Firing t) where
  rnf !_ = ()

-- Measure the running time
benchFiring :: forall t m. MonadReflexHost' t m => (forall a. m a -> IO a) -> TestCase -> Int -> IO ()
benchFiring runHost tc n = runHost $ do
  let runIterations :: m a -> m ()
      runIterations test = replicateM_ (10 * n) $ do
        result <- test
        liftIO $ evaluate result
  case tc of
    TestE _ p -> do
      (h, s) <- setupFiring p
      runIterations $ readSchedule_ s $ readEvent h
    TestB _ p -> do
      (b, s) <- runPlan p
      runIterations $ readSchedule_ (makeDense s) $ sample b

waitForFinalizers :: IO ()
waitForFinalizers = do
  performGC
  x <- getCurrentTime
  isFinalized <- newIORef False
  mkWeakPtr x $ Just $ writeIORef isFinalized True
  performGC
  fix $ \loop -> do
    f <- readIORef isFinalized
    unless f $ do
      threadDelay 1
      loop

benchmarks :: [(String, Int -> IO ())]
benchmarks = implGroup "spider" runSpiderHost cases
  where
    implGroup :: MonadReflexHost' t m => String -> (forall a. m a -> IO a) -> [(String, TestCase)] -> [(String, Int -> IO ())]
    implGroup name runHost = group name . fmap (second (benchFiring runHost))
    group name = fmap $ first ((name <> "/") <>)
    sub n frames = group ("subscribing " <> show (n, frames)) $ Focused.subscribing n frames
    headEs n frames = group ("headE " <> show (n, frames)) $ Focused.headEs n frames
    firing n = group ("firing " <> show n) $ Focused.firing n
    merging n = group ("merging " <> show n) $ Focused.merging n
    fans n = group ("fans " <> show n) $ Focused.fans n
    mergePatches n = group ("mergePatches " <> show n) $ Focused.mergePatches n
    dynamics n = group ("dynamics " <> show n) $ Focused.dynamics n
    shared w = group ("sharedInvalidators " <> show w) $ Focused.sharedInvalidators w
    eventWriter w = group ("eventWriter " <> show w) $ Focused.eventWriters w
    eventsDying n = group ("eventsDying " <> show n) $ Focused.eventsDying n
    eventsDyingPerFrame n = group ("eventsDyingPerFrame " <> show n) $ Focused.eventsDyingPerFrame n
    giantCycle n frames = group ("giantCycle " <> show (n, frames)) $ Focused.giantCycles n frames
    dyingCascade n frames = group ("dyingCascade " <> show (n, frames)) $ Focused.dyingCascades n frames
    pullDiamond depth frames = group ("pullDiamond " <> show (depth, frames)) $ Focused.pullDiamonds depth frames
    emptyFrame frames = group ("emptyFrame " <> show frames) $ Focused.emptyFrames frames
    cases =
      concat
        [ sub 100 40
        , headEs 100 40
        , dynamics 100
        , dynamics 1000
        , firing 1000
        , firing 10000
        , merging 10
        , merging 50
        , merging 100
        , merging 200
        , fans 10
        , fans 100
        , mergePatches 100
        , mergePatches 1000
        , shared 30
        , shared 100
        , shared 300
        , shared 1000
        , eventWriter 100
        , eventWriter 1000
        , eventsDying 100
        , eventsDying 200
        , eventsDying 400
        , eventsDyingPerFrame 1000
        , eventsDyingPerFrame 2000
        , eventsDyingPerFrame 4000
        , giantCycle 2000 2
        , giantCycle 10000 1
        , dyingCascade 1000 2
        , dyingCascade 2000 1
        , pullDiamond 16 10
        , emptyFrame 10000
        ]

pattern RunTestCaseFlag = "--run-test-case"

spawnBenchmark :: String -> Benchmark
spawnBenchmark name = bench name . toBenchmarkable $ \n -> do
  self <- getExecutablePath
  callProcess self [RunTestCaseFlag, name, show n, "+RTS", "-N1"]

foreign import ccall unsafe "myCapabilityHasOtherRunnableThreads" myCapabilityHasOtherRunnableThreads :: IO Bool

main :: IO ()
main = do
  args <- getArgs
  case args of
    RunTestCaseFlag : t -> case t of
      [name, readMaybe -> Just count] -> do
        case lookup name benchmarks of
          Just testCase -> testCase count
          Nothing -> $failure $ "--run-test-case: unknown test case " <> name
        performGC
        fix $ \loop -> bool (return ()) (yield >> loop) =<< myCapabilityHasOtherRunnableThreads
        return ()
      _ -> $failure "--run-test-case: expected test name and iteration count to follow"
    _ -> defaultMainWith (defaultConfig {timeLimit = 20, csvFile = Just "dmap-original.csv", reportFile = Just "report.html"}) $ fmap (spawnBenchmark . fst) benchmarks
