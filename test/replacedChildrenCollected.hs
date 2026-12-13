{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Regression tests for space leaks in the keyed 'Adjustable' traversals: a
-- child that a patch replaces must become garbage, also when it was built at
-- the start.
module Main where

import Control.Monad (replicateM_, void)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Dependent.Map as DMap
import Data.Dependent.Sum (DSum ((:=>)))
import Data.Functor.Identity (Identity (..))
import Data.Functor.Misc (ComposeMaybe (..), Const2 (..))
import Data.IORef (IORef, mkWeakIORef, modifyIORef', newIORef, readIORef)
import qualified Data.IntMap as IntMap
import Data.Maybe (isJust)
import System.Mem (performMajorGC)
import System.Mem.Weak (Weak, deRefWeak)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit

import Reflex
import Reflex.Host.Class

type T = SpiderTimeline Global

type Network = Event T () -> IO (IORef ()) -> Event T () -> PerformEventT T (SpiderHost Global) ()

replacementCount :: Int
replacementCount = 100

-- | Runs a network whose children each refer to an 'IORef' from
-- @newChildRef@, fires @replace@ 'replacementCount' times, and checks that
-- only the newest child's 'IORef' is still alive.
onlyTheNewestChildIsAlive :: Network -> Assertion
onlyTheNewestChildIsAlive network = do
  childWeaksNewestFirst <- newIORef ([] :: [Weak (IORef ())])
  let newChildRef = do
        childRef <- newIORef ()
        weak <- mkWeakIORef childRef $ pure ()
        modifyIORef' childWeaksNewestFirst (weak :)
        pure childRef
  aliveNewestFirst <- runSpiderHost $ do
    (replace, replaceTriggerRef) <- newEventWithTriggerRef
    (pulse, pulseTriggerRef) <- newEventWithTriggerRef
    (_, _, _, FireCommand fire) <-
      hostPerformEventTAndRead (network pulse newChildRef replace) pure () (\_ () -> pure $ Right @() ())
    let fireTrigger triggerRef = do
          Just trigger <- liftIO $ readIORef triggerRef
          void $ fire [trigger :=> Identity ()] () (\() -> pure $ Right @() ())
    replicateM_ replacementCount $ fireTrigger replaceTriggerRef
    aliveNewestFirst <- liftIO $ do
      performMajorGC
      traverse (fmap isJust . deRefWeak) =<< readIORef childWeaksNewestFirst
    -- Uses the network after the check, so that the GC can't collect it.
    fireTrigger pulseTriggerRef
    pure aliveNewestFirst
  assertEqual "children built" (replacementCount + 1) (length aliveNewestFirst)
  assertEqual
    "alive children, numbered from the newest"
    [0]
    [age | (age, True) <- zip [0 :: Int ..] aliveNewestFirst]

main :: IO ()
main =
  defaultMain $
    testGroup
      "replaced children are collected"
      [ testCase "traverseIntMapWithKeyWithAdjust, PerformEventT" $
          onlyTheNewestChildIsAlive $ \pulse newChildRef replace -> do
            let child _ () = do
                  childRef <- liftIO newChildRef
                  performEvent_ $ liftIO (readIORef childRef) <$ pulse
            void $ traverseIntMapWithKeyWithAdjust child (IntMap.singleton 0 ()) (replaceKeyZero <$ replace)
      , testCase "traverseIntMapWithKeyWithAdjust, EventWriterT" $
          onlyTheNewestChildIsAlive $ \pulse newChildRef replace -> do
            let child _ () = do
                  childRef <- liftIO newChildRef
                  tellEvent $ [childRef] <$ pulse
            (_, written) <- runEventWriterT $ traverseIntMapWithKeyWithAdjust child (IntMap.singleton 0 ()) (replaceKeyZero <$ replace)
            performEvent_ $ liftIO . mapM_ readIORef <$> written
      , testCase "traverseDMapWithKeyWithAdjust, PerformEventT" $
          onlyTheNewestChildIsAlive $ \pulse newChildRef replace -> do
            let child :: Const2 Int () a -> Identity a -> PerformEventT T (SpiderHost Global) (Identity a)
                child Const2 {} v = do
                  childRef <- liftIO newChildRef
                  performEvent_ $ liftIO (readIORef childRef) <$ pulse
                  pure v
                keyZero = Const2 0 :: Const2 Int () ()
            void $
              traverseDMapWithKeyWithAdjust
                child
                (DMap.singleton keyZero (Identity ()))
                (PatchDMap (DMap.singleton keyZero (ComposeMaybe (Just (Identity ())))) <$ replace)
      ]
  where
    replaceKeyZero = PatchIntMap $ IntMap.singleton 0 (Just ())
