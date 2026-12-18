{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | This module defines 'TriggerEvent', which describes actions that may create
-- new 'Event's that can be triggered from 'IO'.
module Reflex.TriggerEvent.Class
  ( TriggerEvent (..)
  , TriggerableEvent (..)
  , trigger
  ) where

import Control.Monad.Reader
import Control.Monad.State
import qualified Control.Monad.State.Strict as Strict
import Control.Monad.Trans.Maybe (MaybeT)

import Reflex.Class

-- TODO: Shouldn't have IO hard-coded

-- | An event which can be triggered. In the current implementation the
-- occurrence happens in some new frame in the future rather than synchronously.
--
-- An event from 'newTriggerableEvent' also ends once its trigger function is
-- unreachable. To get that, avoid keeping the whole record alive by pattern
-- matching on the record and keeping the event and 'markEnded' separately, or
-- making sure field selections like @triggerableEvent te@ are fully evaluated.
data TriggerableEvent t a = TriggerableEvent
  { triggerableEvent :: Event t a
  , triggerWithOnComplete :: a -> IO () -> IO ()
  -- ^ The function triggering an event occurrence, which itself takes an "on
  -- complete" callback invoked when the event has finished firing. This allows
  -- blocking until the occurrence has been processed.
  , markEnded :: IO ()
  -- ^ Call this to mark the event as no longer occurring. Triggers up to the
  -- call will still be processed, but future triggers will be no-ops. The
  -- implementation uses this knowledge to collect garbage and save work.
  }

-- | Like 'triggerWithOnComplete' without the "on complete" callback.
trigger :: TriggerableEvent t a -> (a -> IO ())
trigger te a = triggerWithOnComplete te a (pure ())

-- | 'TriggerEvent' represents actions that can create 'Event's that can be
-- triggered by 'IO' actions.
class Monad m => TriggerEvent t m | m -> t where
  -- | Create a triggerable 'Event'.
  newTriggerableEvent :: m (TriggerableEvent t a)
  default newTriggerableEvent :: (m ~ f m', MonadTrans f, TriggerEvent t m') => m (TriggerableEvent t a)
  newTriggerableEvent = lift newTriggerableEvent

  -- | Create a triggerable 'Event' with a setup/teardown function. Setup,
  -- teardown and 'markEnded' work as in
  -- 'Reflex.Host.Class.newLazyEventWithTrigger'. See 'TriggerableEvent'
  -- for an explanation of the return value.
  newLazyTriggerableEvent :: ((a -> IO () -> IO ()) -> IO (IO ())) -> m (TriggerableEvent t a)
  default newLazyTriggerableEvent :: (m ~ f m', MonadTrans f, TriggerEvent t m') => ((a -> IO () -> IO ()) -> IO (IO ())) -> m (TriggerableEvent t a)
  newLazyTriggerableEvent = lift . newLazyTriggerableEvent

  -- | Like 'newTriggerEventWithOnComplete' without the "on complete" callback.
  newTriggerEvent :: m (Event t a, a -> IO ())
  newTriggerEvent = do
    TriggerableEvent event triggerOccurrence _ <- newTriggerableEvent
    pure (event, \a -> triggerOccurrence a (pure ()))

  -- | Like 'newTriggerableEvent', but returns only the event and its trigger
  -- function. The event ends once the trigger function is unreachable.
  newTriggerEventWithOnComplete :: m (Event t a, a -> IO () -> IO ())
  newTriggerEventWithOnComplete = do
    TriggerableEvent event triggerOccurrence _ <- newTriggerableEvent
    pure (event, triggerOccurrence)

  -- | Like 'newLazyTriggerableEvent', but returns only the 'Event', which
  -- never ends.
  newEventWithLazyTriggerWithOnComplete :: ((a -> IO () -> IO ()) -> IO (IO ())) -> m (Event t a)
  newEventWithLazyTriggerWithOnComplete setup = triggerableEvent <$> newLazyTriggerableEvent setup

{-# DEPRECATED newEventWithLazyTriggerWithOnComplete "Use newLazyTriggerableEvent" #-}

instance TriggerEvent t m => TriggerEvent t (ReaderT r m) where
  newTriggerableEvent = lift newTriggerableEvent
  newLazyTriggerableEvent = lift . newLazyTriggerableEvent

instance TriggerEvent t m => TriggerEvent t (StateT s m) where
  newTriggerableEvent = lift newTriggerableEvent
  newLazyTriggerableEvent = lift . newLazyTriggerableEvent

instance TriggerEvent t m => TriggerEvent t (Strict.StateT s m) where
  newTriggerableEvent = lift newTriggerableEvent
  newLazyTriggerableEvent = lift . newLazyTriggerableEvent

instance TriggerEvent t m => TriggerEvent t (MaybeT m) where
  newTriggerableEvent = lift newTriggerableEvent
  newLazyTriggerableEvent = lift . newLazyTriggerableEvent
