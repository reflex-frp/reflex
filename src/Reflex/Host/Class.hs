{-# LANGUAGE CPP #-}
{-# LANGUAGE DefaultSignatures #-}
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

-- | A Reflex implementation that a 'MonadReflexHost' can run.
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
  -- | Root events in the occurrence list of 'hostFrameAndRead'.
  type EventTrigger t :: Type -> Type

  -- | Gives a read phase access to an event with 'readEvent'.
  type EventHandle t :: Type -> Type

  -- | The monad of the build action of 'hostFrameAndRead'.
  type HostFrame t :: Type -> Type

-- | Monads in which a host can get an 'EventHandle' for an event.
class (Reflex t, Monad m) => MonadSubscribeEvent t m | m -> t where
  -- | Return a handle for reading the event with 'readEvent'. The callback is
  -- called when the implementation knows that the event won't occur anymore.
  -- The callback must not run a frame. If the event is already
  -- known to not occur, 'Nothing' is returned.
  subscribeEventUntilEnd
    :: IO ()
    -> Event t a
    -> m (Maybe (EventHandle t a))
  default subscribeEventUntilEnd
    :: (m ~ f m', MonadTrans f, MonadSubscribeEvent t m')
    => IO ()
    -> Event t a
    -> m (Maybe (EventHandle t a))
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

  -- | Like 'subscribeEventUntilEnd', but without the callback.
  subscribeEvent :: Event t a -> m (EventHandle t a)
  default subscribeEvent
    :: (m ~ f m', MonadTrans f, MonadSubscribeEvent t m')
    => Event t a
    -> m (EventHandle t a)
  subscribeEvent = lift . subscribeEvent

-- | Monads that can read events, such as the 'ReadPhase' of a host.
class (ReflexHost t, Applicative m, Monad m) => MonadReadEvent t m | m -> t where
  -- | Return the event's occurrence at the frame's time, or 'Nothing' if it
  -- doesn't occur.
  readEvent :: EventHandle t a -> m (Maybe a)

-- | A monad where new events fed from external sources can be created.
class (Applicative m, Monad m) => MonadReflexCreateTrigger t m | m -> t where
  -- | Create a root 'Event' (one that doesn't depend on other events) and its
  -- trigger. The event occurs at /t/ when its trigger is in the occurrence
  -- list of the 'hostFrameAndRead' call at /t/.
  --
  -- The setup callback runs before the event can affect the program, so you can
  -- start the event source only when it's needed. It gets the trigger too to
  -- help you avoid an 'mfix'. It returns a teardown action, which may run some
  -- time after the event stops affecting the program. After a teardown the
  -- event can be set up again, and a teardown always finishes before the next
  -- setup starts.
  --
  -- Setup and teardown must not run a frame.
  --
  -- Returns an action that marks the event as ended. The event ends at the
  -- start of the next frame, and after that the trigger does nothing.
  -- Implementations use this to stop doing work and free memory. You can call
  -- the end action more than once.
  newLazyEventWithTrigger :: (EventTrigger t a -> IO (IO ())) -> m (Event t a, EventTrigger t a, IO ())

  -- Note about 'newEventWithTrigger': implementations could mark an event as
  -- ended using a finalizer on the trigger; this doesn't work for the lazy
  -- version since events can be arbitrarily resurrected as long as the Event
  -- itself is referenced.

  -- | Like 'newLazyEventWithTrigger' but without setup and teardown.
  newEventWithTrigger :: m (Event t a, EventTrigger t a, IO ())

  -- | Like 'newLazyEventWithTrigger', for an event with a key. Each key's
  -- event is set up and torn down separately. The end action ends the events of
  -- all keys.
  newFanEventWithTrigger
    :: GCompare k
    => (forall a. k a -> EventTrigger t a -> IO (IO ()))
    -> m (EventSelector t k, TriggerSelector t k, IO ())

-- | The triggers of a root created by 'newFanEventWithTrigger'.
newtype TriggerSelector t k = TriggerSelector {selectTrigger :: forall a. k a -> EventTrigger t a}

-- | Like 'newEventWithTrigger', without the end action.
newEventAndTrigger :: MonadReflexCreateTrigger t m => m (Event t a, EventTrigger t a)
newEventAndTrigger = (\(e, trigger, _) -> (e, trigger)) <$> newEventWithTrigger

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
  -- | The monad of the read phase of 'hostFrameAndRead'.
  type ReadPhase m :: Type -> Type

  -- | Run a 'HostFrame' build action at time /t/. The events of the
  -- 'EventTrigger's that it returns occur at /t/ with the given values. The
  -- read phase then reads event occurrences and samples behaviors at /t/. The
  -- next 'hostFrameAndRead' runs at /t+1/.
  --
  -- The list must not contain a trigger twice. The @debug-frame@ Cabal flag
  -- makes a duplicate trigger throw an exception, at a small performance cost.
  --
  -- Note: Even when you set up a Reflex application without external
  -- occurrences, it can be important to read events, since an event from 'now'
  -- occurs at /t/.
  hostFrameAndRead :: HostFrame t ([DSum (EventTrigger t) Identity], ReadPhase m a) -> m a

-- | Like 'hostFrameAndRead', but without the 'HostFrame' action.
fireEventsAndRead :: MonadReflexHost t m => [DSum (EventTrigger t) Identity] -> ReadPhase m a -> m a
fireEventsAndRead inputs readPhase = hostFrameAndRead $ pure (inputs, readPhase)
{-# INLINE fireEventsAndRead #-}

-- | Like 'hostFrameAndRead' but without any external event occurrences or
-- reading of event occurrences.
--
-- This function can be used when you want to use 'sample' and 'hold' without
-- external event occurrences. Be warned though: you might forget to read an
-- occurrence of 'now'; this event occurs without any external occurrence. See
-- the note on 'hostFrameAndRead'.
runHostFrame :: MonadReflexHost t m => HostFrame t a -> m a
runHostFrame hostFrame = hostFrameAndRead $ (\a -> ([], pure a)) <$> hostFrame
{-# INLINE runHostFrame #-}

-- | Like 'fireEventsAndRead', but without reading any events.
fireEvents :: MonadReflexHost t m => [DSum (EventTrigger t) Identity] -> m ()
fireEvents dm = fireEventsAndRead dm $ return ()
{-# INLINE fireEvents #-}

--------------------------------------------------------------------------------
-- Instances
--------------------------------------------------------------------------------

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (ReaderT r m) where
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  newEventWithTrigger = lift newEventWithTrigger

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (ReaderT r m) where
  subscribeEvent = lift . subscribeEvent
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

instance MonadReflexHost t m => MonadReflexHost t (ReaderT r m) where
  type ReadPhase (ReaderT r m) = ReadPhase m
  hostFrameAndRead = lift . hostFrameAndRead

instance (MonadReflexCreateTrigger t m, Monoid w) => MonadReflexCreateTrigger t (WriterT w m) where
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  newEventWithTrigger = lift newEventWithTrigger

instance (MonadSubscribeEvent t m, Monoid w) => MonadSubscribeEvent t (WriterT w m) where
  subscribeEvent = lift . subscribeEvent
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

instance (MonadReflexHost t m, Monoid w) => MonadReflexHost t (WriterT w m) where
  type ReadPhase (WriterT w m) = ReadPhase m
  hostFrameAndRead = lift . hostFrameAndRead

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (StateT s m) where
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  newEventWithTrigger = lift newEventWithTrigger

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (StateT r m) where
  subscribeEvent = lift . subscribeEvent
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

instance MonadReflexHost t m => MonadReflexHost t (StateT s m) where
  type ReadPhase (StateT s m) = ReadPhase m
  hostFrameAndRead = lift . hostFrameAndRead

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (Strict.StateT s m) where
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  newEventWithTrigger = lift newEventWithTrigger

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (Strict.StateT r m) where
  subscribeEvent = lift . subscribeEvent
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

instance MonadReflexHost t m => MonadReflexHost t (Strict.StateT s m) where
  type ReadPhase (Strict.StateT s m) = ReadPhase m
  hostFrameAndRead = lift . hostFrameAndRead

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (ContT r m) where
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  newEventWithTrigger = lift newEventWithTrigger

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (ContT r m) where
  subscribeEvent = lift . subscribeEvent
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

instance MonadReflexHost t m => MonadReflexHost t (ContT r m) where
  type ReadPhase (ContT r m) = ReadPhase m
  hostFrameAndRead = lift . hostFrameAndRead

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (ExceptT e m) where
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  newEventWithTrigger = lift newEventWithTrigger

instance MonadSubscribeEvent t m => MonadSubscribeEvent t (ExceptT r m) where
  subscribeEvent = lift . subscribeEvent
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

instance MonadReflexHost t m => MonadReflexHost t (ExceptT e m) where
  type ReadPhase (ExceptT e m) = ReadPhase m
  hostFrameAndRead = lift . hostFrameAndRead

instance (MonadReflexCreateTrigger t m, Monoid w) => MonadReflexCreateTrigger t (RWST r w s m) where
  newFanEventWithTrigger initializer = lift $ newFanEventWithTrigger initializer
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  newEventWithTrigger = lift newEventWithTrigger

instance (MonadSubscribeEvent t m, Monoid w) => MonadSubscribeEvent t (RWST r w s m) where
  subscribeEvent = lift . subscribeEvent
  subscribeEventUntilEnd onEnd = lift . subscribeEventUntilEnd onEnd

instance (MonadReflexHost t m, Monoid w) => MonadReflexHost t (RWST r w s m) where
  type ReadPhase (RWST r w s m) = ReadPhase m
  hostFrameAndRead = lift . hostFrameAndRead
