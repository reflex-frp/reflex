{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-full-laziness -fno-cse #-}

-- | Checks of what a host sees through trigger refs and event handles.
module Main (main) where

import Control.Concurrent (yield)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, tryTakeMVar)
import Control.Exception (evaluate)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Ref (readRef)
import Data.Dependent.Sum ((==>))
import Data.IORef
import Data.Maybe (catMaybes, isNothing)
import System.Mem (performMajorGC)
import System.Mem.Weak (mkWeakPtr)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit

import Reflex
import Reflex.Host.Class

type T = SpiderTimeline Global

type TriggerRef a = IORef (Maybe (EventTrigger T a))

main :: IO ()
main =
  defaultMain $
    testGroup
      "hostTriggerChecks"
      [ triggerKeptAcrossTeardownReachesNewSubscribers
      , coincidenceOfRootWithoutSubscribers
      , coincidenceOfRootWithSubscriber
      , coincidenceOfRootFiredThroughKeptTrigger
      , droppedEventHandleTearsDownRoot
      ]

triggerKeptAcrossTeardownReachesNewSubscribers :: TestTree
triggerKeptAcrossTeardownReachesNewSubscribers =
  testCase "a trigger kept from before a teardown reaches the root's new subscribers" $ do
    (torndown, occurrence) <- runSpiderHost $ do
      (e, triggerRef) <- newLazyEventWithTriggerRef
      keptTrigger <- triggerOfShortSubscription e triggerRef
      liftIO collectAndSettle
      torndown <- isNothing <$> readRef triggerRef
      handle <- runHostFrame $ subscribeEvent e
      occurrence <- fireEventsAndRead [keptTrigger ==> 1] $ sequence =<< readEvent handle
      pure (torndown, occurrence)
    assertBool "the event was torn down before the frame" torndown
    assertEqual "occurrence read through the handle" (Just 1) occurrence

-- | In "Reflex.Pure", @coincidence (inner <\$ outer)@ occurs whenever @outer@
-- and @inner@ occur at the same instant. Only a host that fires several
-- triggers in one frame can run into this.
coincidenceOfRootWithoutSubscribers :: TestTree
coincidenceOfRootWithoutSubscribers =
  testCase "coincidence of a root that has no subscriber before the frame" $ do
    occurrence <- runSpiderHost $ do
      (outer, outerTrigger) <- newEventAndTrigger
      (inner, innerTrigger) <- newEventAndTrigger
      handle <- runHostFrame $ subscribeEvent $ coincidence (inner <$ outer)
      fireOuterAndInner handle (Just outerTrigger) (Just innerTrigger)
    assertEqual "occurrence of the coincidence" (Just 2) occurrence

coincidenceOfRootWithSubscriber :: TestTree
coincidenceOfRootWithSubscriber =
  testCase "coincidence of a root that has a subscriber when the host reads its trigger ref" $ do
    occurrence <- runSpiderHost $ do
      (outer, outerTriggerRef) <- newLazyEventWithTriggerRef
      (inner, innerTriggerRef) <- newLazyEventWithTriggerRef
      (innerHandle, handle) <- runHostFrame $ (,) <$> subscribeEvent inner <*> subscribeEvent (coincidence (inner <$ outer))
      outerTrigger <- readRef outerTriggerRef
      innerTrigger <- readRef innerTriggerRef
      occurrence <- fireOuterAndInner handle outerTrigger innerTrigger
      _ <- liftIO $ evaluate innerHandle
      pure occurrence
    assertEqual "occurrence of the coincidence" (Just 2) occurrence

coincidenceOfRootFiredThroughKeptTrigger :: TestTree
coincidenceOfRootFiredThroughKeptTrigger =
  testCase "coincidence of a root fired through a trigger kept from before its teardown" $ do
    (torndown, occurrence) <- runSpiderHost $ do
      (outer, outerTriggerRef) <- newLazyEventWithTriggerRef
      (inner, innerTriggerRef) <- newLazyEventWithTriggerRef
      keptInnerTrigger <- triggerOfShortSubscription inner innerTriggerRef
      liftIO collectAndSettle
      torndown <- isNothing <$> readRef innerTriggerRef
      handle <- runHostFrame $ subscribeEvent $ coincidence (inner <$ outer)
      outerTrigger <- readRef outerTriggerRef
      occurrence <- fireOuterAndInner handle outerTrigger (Just keptInnerTrigger)
      pure (torndown, occurrence)
    assertBool "inner was torn down before the frame" torndown
    assertEqual "occurrence of the coincidence" (Just 2) occurrence

droppedEventHandleTearsDownRoot :: TestTree
droppedEventHandleTearsDownRoot =
  testCase "dropping the only event handle runs the root's teardown" $ do
    setUpCount <- newIORef (0 :: Int)
    countWhileSubscribed <- runSpiderHost $ do
      (e, _) <- newEventWithTrigger $ \_ -> do
        modifyIORef' setUpCount succ
        pure $ modifyIORef' setUpCount pred
      subscribeAndDropHandle e
      liftIO $ readIORef setUpCount
    collectAndSettle
    countAfterCollection <- readIORef setUpCount
    assertEqual "set-up count with a live handle" 1 countWhileSubscribed
    assertEqual "set-up count after the handle is collected" 0 countAfterCollection

-- | A root whose setup writes its trigger to the ref and whose teardown
-- empties the ref.
newLazyEventWithTriggerRef :: SpiderHost Global (Event T Int, TriggerRef Int)
newLazyEventWithTriggerRef = do
  triggerRef <- liftIO $ newIORef Nothing
  (e, _) <- newEventWithTrigger $ \trigger -> do
    writeIORef triggerRef (Just trigger)
    pure $ writeIORef triggerRef Nothing
  pure (e, triggerRef)

{-# NOINLINE subscribeAndDropHandle #-}
subscribeAndDropHandle :: Event T Int -> SpiderHost Global ()
subscribeAndDropHandle e = void $ runHostFrame $ subscribeEvent e

{-# NOINLINE triggerOfShortSubscription #-}
triggerOfShortSubscription :: Event T Int -> TriggerRef Int -> SpiderHost Global (EventTrigger T Int)
triggerOfShortSubscription e triggerRef = do
  _ <- runHostFrame $ subscribeEvent e
  readRef triggerRef >>= \case
    Just trigger -> pure trigger
    Nothing -> liftIO $ assertFailure "subscribing didn't set up the root"

fireOuterAndInner
  :: EventHandle T Int
  -> Maybe (EventTrigger T Int)
  -> Maybe (EventTrigger T Int)
  -> SpiderHost Global (Maybe Int)
fireOuterAndInner handle outerTrigger innerTrigger =
  fireEventsAndRead (catMaybes [(==> 1) <$> outerTrigger, (==> 2) <$> innerTrigger]) $
    sequence =<< readEvent handle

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
  _ <- evaluate weakSentinel
  pure ()
