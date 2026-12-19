{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- for deprecated NotReady and PostBuild constraints
{-# OPTIONS_GHC -Wno-deprecations #-}

module Reflex.Host.Headless where

import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Fix (MonadFix, fix)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Primitive (PrimMonad)
import Control.Monad.Ref (MonadRef, Ref)
import Data.Dependent.Sum (DSum (..), (==>))
import Data.Foldable (for_)
import Data.IORef (IORef)

import Reflex
import Reflex.Host.Class

type MonadHeadlessApp t m =
  ( Reflex t
  , Adjustable t m
  , MonadCatch m
  , MonadFix (Performable m)
  , MonadFix m
  , MonadHold t (Performable m)
  , MonadHold t m
  , MonadIO (HostFrame t)
  , MonadIO (Performable m)
  , MonadIO m
  , MonadMask m
  , MonadRef (HostFrame t)
  , MonadSample t (Performable m)
  , MonadSample t m
  , MonadThrow m
  , MonadThrow (Performable m)
  , NotReady t m
  , PerformEvent t m
  , PostBuild t m
  , PrimMonad (HostFrame t)
  , Ref (HostFrame t) ~ IORef
  , Ref m ~ IORef
  , ReflexHost t
  , TriggerEvent t m
  )

-- TODO: use denotative language.

-- | Run a headless FRP network. Inside the action, you will most probably use
-- the capabilities provided by the 'TriggerEvent' and 'PerformEvent' type
-- classes to interface the FRP network with the outside world. Useful for
-- testing. Each headless network runs on its own spider timeline.
runHeadlessApp
  :: forall a
   . (forall t m. MonadHeadlessApp t m => m (Event t a))
  -- ^ The action to be run in the headless FRP network. The FRP network is
  -- closed at the first occurrence of the resulting 'Event'.
  -> IO a
runHeadlessApp guest =
  withSpiderTimeline $ runSpiderHostForTimeline $ do
    triggerInvocationQueue <- liftIO newChan
    let stopAtShutdown shutdownEventHandle () = do
          shutdownOccurrence <- readEvent shutdownEventHandle
          pure $ maybe (Right ()) Left shutdownOccurrence
    (_, shutdownEventHandle, shutdownDuringStartup, fireCommand) <-
      hostPerformEventTAndRead
        (runTriggerEventT guest (writeChan triggerInvocationQueue))
        subscribeEvent
        ()
        stopAtShutdown
    case shutdownDuringStartup of
      Left exitResult -> pure exitResult
      Right () -> fix $ \loop -> do
        invocations <- liftIO $ readChan triggerInvocationQueue
        let occurrences = [trigger ==> a | trigger :=> TriggerInvocation a _ <- invocations]
        shutdownOrContinue <- runFireCommandAndRead fireCommand occurrences () (stopAtShutdown shutdownEventHandle)
        liftIO $ for_ invocations $ \(_ :=> TriggerInvocation _ onComplete) -> onComplete
        either pure (const loop) shutdownOrContinue
