{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | This module provides the interface for hosting 'Reflex' engines.  This
-- should only be necessary if you're writing a binding or some other library
-- that provides a core event loop.
module Reflex.Host.Class
  ( ReflexHost (..)
  , MonadSubscribeEvent (..)
  , MonadReadEvent (..)
  , MonadReflexCreateTrigger (..)
  , TriggerSelector (..)
  , newEventAndTrigger
  , MonadReflexHost (..)
  , fireEventsAndRead
  , runHostFrame
  , fireEvents
  ) where

import Control.Monad.Fix
import Control.Monad.Identity
import Control.Monad.Trans
import Control.Monad.Trans.Cont (ContT)
import Control.Monad.Trans.Except (ExceptT)
import Control.Monad.Trans.RWS (RWST)
import Control.Monad.Trans.Reader (ReaderT)
import Control.Monad.Trans.State (StateT)
import qualified Control.Monad.Trans.State.Strict as Strict
import Control.Monad.Trans.Writer (WriterT)
import Data.Dependent.Sum (DSum (..))
import Data.GADT.Compare
import Data.Kind (Type)

import Reflex.Class

-- | Framework implementation support class for the reflex implementation
-- represented by @t@.
class
  ( Reflex t
  , MonadReflexCreateTrigger t (HostFrame t)
  , MonadSample t (HostFrame t)
  , MonadHold t (HostFrame t)
  , MonadFix (HostFrame t)
  , MonadIO (HostFrame t)
  , MonadSubscribeEvent t (HostFrame t)
  ) =>
  ReflexHost t
  where
  type EventTrigger t :: Type -> Type
  type EventHandle t :: Type -> Type
  type HostFrame t :: Type -> Type

-- | Monad in which Events can be 'subscribed'.  This forces all underlying
-- event sources to be initialized, so that the event will fire whenever it
-- ought to.  Events must be subscribed before they are read using readEvent
class (Reflex t, Monad m) => MonadSubscribeEvent t m | m -> t where
  -- | Subscribe to an event and set it up if needed.
  --
  -- This function will create a new 'EventHandle' from an 'Event'. This handle
  -- may then be used via 'readEvent' in the read callback of
  -- 'fireEventsAndRead'.
  --
  -- If the event wasn't subscribed to before (either manually or through a
  -- dependent event or behavior) then this function will cause the event and
  -- all dependencies of this event to be set up.  For example, if the event was
  -- created by 'newEventWithTrigger', then it's callback will be executed.
  --
  -- It's safe to call this function multiple times.
  subscribeEvent :: Event t a -> m (EventHandle t a)

-- | Monad that allows to read events' values.
class (ReflexHost t, Applicative m, Monad m) => MonadReadEvent t m | m -> t where
  -- | Read the value of an 'Event' from an 'EventHandle' (created by calling
  -- 'subscribeEvent').
  --
  -- After event propagation is done, all events can be in two states: either
  -- they are firing with some value or they are not firing.  In the former
  -- case, this function returns @Just act@, where @act@ in an action to read
  -- the current value of the event. In the latter case, the function returns
  -- @Nothing@.
  --
  -- This function is normally used in the calllback for 'fireEventsAndRead'.
  readEvent :: EventHandle t a -> m (Maybe (m a))

-- | A monad where new events fed from external sources can be created.
class (Applicative m, Monad m) => MonadReflexCreateTrigger t m | m -> t where
  -- | Creates a root 'Event' (one that is not based on any other event) and its
  -- trigger. The trigger makes the event occur in a frame created with
  -- 'hostFrameAndRead' or a function derived from it.
  --
  -- When the event might start influencing the behavior of the program (i.e.
  -- when it is "subscribed to" in implementation parlance), the given setup
  -- callback runs so that the event source can be started. (The trigger is
  -- passed to the setup callback again for convenience, to avoid having to use
  -- 'mfix'.)
  --
  -- The callback returns a teardown action, which /might/ run when the event no
  -- longer influences the program (i.e. after the last subscriber is gone). The
  -- event can be set up again after a teardown. A teardown always finished
  -- before the next setup runs.
  --
  -- Setup and teardown must not run a frame.
  newEventWithTrigger :: (EventTrigger t a -> IO (IO ())) -> m (Event t a, EventTrigger t a)

  -- | Like 'newEventWithTrigger', for an event with a key. Each key is set up
  -- and torn down separately.
  newFanEventWithTrigger
    :: GCompare k
    => (forall a. k a -> EventTrigger t a -> IO (IO ()))
    -> m (EventSelector t k, TriggerSelector t k)

-- | The triggers of a root created by 'newFanEventWithTrigger'.
newtype TriggerSelector t k = TriggerSelector {selectTrigger :: forall a. k a -> EventTrigger t a}

-- | Creates a root 'Event' without a setup callback.
newEventAndTrigger :: MonadReflexCreateTrigger t m => m (Event t a, EventTrigger t a)
newEventAndTrigger = newEventWithTrigger $ \_ -> pure (pure ())

-- | 'MonadReflexHost' designates monads that can run reflex frames.
class
  ( ReflexHost t
  , MonadReflexCreateTrigger t m
  , MonadReadEvent t (ReadPhase m)
  , MonadSample t (ReadPhase m)
  , MonadHold t (ReadPhase m)
  ) =>
  MonadReflexHost t m
    | m -> t
  where
  type ReadPhase m :: Type -> Type

  -- | Run a 'HostFrame' action and, in the same instant, fire the triggers
  -- it produces and observe the results.
  --
  -- The build action runs first and returns its result. After hold
  -- initializations are processed (which subscribes holds to their events,
  -- populating event trigger refs), the trigger extraction action runs and
  -- returns the triggers to fire in this frame. Just like with
  -- 'fireEventsAndRead', this list must not contain a trigger twice. The
  -- triggers are then propagated, the read phase observes the settled frame,
  -- and only then does finalization advance time. This matches the pure
  -- reference semantics where build and frame 0 are the same instant, so a
  -- build-time 'now' is observable.
  --
  -- This is the sole primitive of the class: every frame an instance can run
  -- goes through it, so building, firing, and reading cannot disagree about
  -- what an instant is. 'fireEventsAndRead' (a frame with no build) and
  -- 'runHostFrame' (a frame with no external triggers and no observation)
  -- are derived from it.
  hostFrameAndRead :: HostFrame t a -> (a -> HostFrame t [DSum (EventTrigger t) Identity]) -> (a -> ReadPhase m b) -> m b

-- | Propagate some events firings and read the values of events afterwards.
--
-- This function will create a new frame to fire the given events. It will
-- then update all dependent events and behaviors. After that is done, the
-- given callback is executed which allows to read the final values of events
-- and check whether they have fired in this frame or not.
--
-- All events that are given are fired at the same time. If a trigger is listed
-- twice, the behavior is undefined for efficiency reasons. For safety or
-- debugging purposes, the @debug-frame@ Cabal flag can be used: it causes an
-- exception to be thrown when the any-trigger-once-per-frame rule is violated.
--
-- This function is typically used in the main loop of a reflex framework
-- implementation.  The main loop waits for external events to happen (such as
-- keyboard input or a mouse click) and then fires the corresponding events
-- using this function. The read callback can be used to read output events
-- and perform a corresponding response action to the external event.
fireEventsAndRead :: MonadReflexHost t m => [DSum (EventTrigger t) Identity] -> ReadPhase m a -> m a
fireEventsAndRead inputs readPhase =
  hostFrameAndRead (pure ()) (const (pure inputs)) (const readPhase)
{-# INLINE fireEventsAndRead #-}

-- | Run a frame without any events firing and without observing the frame.
--
-- This function should be used when you want to use 'sample' and 'hold' when
-- no events are currently firing.
--
-- This function is commonly used to set up the basic event network when the
-- application starts up.
runHostFrame :: MonadReflexHost t m => HostFrame t a -> m a
runHostFrame hostFrame = hostFrameAndRead hostFrame (const (pure [])) pure
{-# INLINE runHostFrame #-}

-- | Like 'fireEventsAndRead', but without reading any events.
fireEvents :: MonadReflexHost t m => [DSum (EventTrigger t) Identity] -> m ()
fireEvents dm = fireEventsAndRead dm $ return ()
{-# INLINE fireEvents #-}

--------------------------------------------------------------------------------
-- Instances
--------------------------------------------------------------------------------

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (ReaderT r m) where
  newEventWithTrigger = lift . newEventWithTrigger
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (ReaderT r m) where
  subscribeEvent = lift . subscribeEvent

instance MonadReflexHost t m => MonadReflexHost t (ReaderT r m) where
  type ReadPhase (ReaderT r m) = ReadPhase m
  hostFrameAndRead build getTriggers readPhase = lift $ hostFrameAndRead build getTriggers readPhase

instance (MonadReflexCreateTrigger t m, Monoid w) => MonadReflexCreateTrigger t (WriterT w m) where
  newEventWithTrigger = lift . newEventWithTrigger
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer

instance (MonadSubscribeEvent t m, Monoid w) => MonadSubscribeEvent t (WriterT w m) where
  subscribeEvent = lift . subscribeEvent

instance (MonadReflexHost t m, Monoid w) => MonadReflexHost t (WriterT w m) where
  type ReadPhase (WriterT w m) = ReadPhase m
  hostFrameAndRead build getTriggers readPhase = lift $ hostFrameAndRead build getTriggers readPhase

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (StateT s m) where
  newEventWithTrigger = lift . newEventWithTrigger
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (StateT r m) where
  subscribeEvent = lift . subscribeEvent

instance MonadReflexHost t m => MonadReflexHost t (StateT s m) where
  type ReadPhase (StateT s m) = ReadPhase m
  hostFrameAndRead build getTriggers readPhase = lift $ hostFrameAndRead build getTriggers readPhase

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (Strict.StateT s m) where
  newEventWithTrigger = lift . newEventWithTrigger
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (Strict.StateT r m) where
  subscribeEvent = lift . subscribeEvent

instance MonadReflexHost t m => MonadReflexHost t (Strict.StateT s m) where
  type ReadPhase (Strict.StateT s m) = ReadPhase m
  hostFrameAndRead build getTriggers readPhase = lift $ hostFrameAndRead build getTriggers readPhase

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (ContT r m) where
  newEventWithTrigger = lift . newEventWithTrigger
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (ContT r m) where
  subscribeEvent = lift . subscribeEvent

instance MonadReflexHost t m => MonadReflexHost t (ContT r m) where
  type ReadPhase (ContT r m) = ReadPhase m
  hostFrameAndRead build getTriggers readPhase = lift $ hostFrameAndRead build getTriggers readPhase

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (ExceptT e m) where
  newEventWithTrigger = lift . newEventWithTrigger
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (ExceptT r m) where
  subscribeEvent = lift . subscribeEvent

instance MonadReflexHost t m => MonadReflexHost t (ExceptT e m) where
  type ReadPhase (ExceptT e m) = ReadPhase m
  hostFrameAndRead build getTriggers readPhase = lift $ hostFrameAndRead build getTriggers readPhase

instance (MonadReflexCreateTrigger t m, Monoid w) => MonadReflexCreateTrigger t (RWST r w s m) where
  newEventWithTrigger = lift . newEventWithTrigger
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer

instance (MonadSubscribeEvent t m, Monoid w) => MonadSubscribeEvent t (RWST r w s m) where
  subscribeEvent = lift . subscribeEvent

instance (MonadReflexHost t m, Monoid w) => MonadReflexHost t (RWST r w s m) where
  type ReadPhase (RWST r w s m) = ReadPhase m
  hostFrameAndRead build getTriggers readPhase = lift $ hostFrameAndRead build getTriggers readPhase
