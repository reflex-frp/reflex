{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | This module defines 'TriggerEvent', which describes actions that may create
-- new 'Event's that can be triggered from 'IO'.
module Reflex.TriggerEvent.Class
  ( TriggerEvent (..)
  , newTriggerEvent
  , newTriggerEventWithOnComplete
  , newEventWithLazyTriggerWithOnComplete
  ) where

import Control.Monad.Reader
import Control.Monad.State
import qualified Control.Monad.State.Strict as Strict
import Control.Monad.Trans.Maybe (MaybeT)

import Reflex.Class

-- TODO: Shouldn't have IO hard-coded

-- | 'TriggerEvent' represents actions that can create 'Event's that can be
-- triggered by 'IO' actions.
class Monad m => TriggerEvent t m | m -> t where
  -- | Create an 'Event' and the function that fires it.  The function takes
  -- the value and a callback to invoke once the 'Event' occurrence has
  -- finished firing.  The resulting 'Event' will fire at some point in the
  -- future; this may not be synchronous.
  --
  -- The setup gets the same kind of function when the 'Event' gets its first
  -- subscriber, so that external listeners can be subscribed lazily, and it
  -- returns the teardown to run when the 'Event' is no longer being listened
  -- to.  Note that the setup/teardown may happen multiple times, and there is
  -- no guarantee that the teardown will be executed promptly, or even at all,
  -- in the case of program termination.  The setup and teardown must not run
  -- a frame.
  newTriggerEventWithSetup :: ((a -> IO () -> IO ()) -> IO (IO ())) -> m (Event t a, a -> IO () -> IO ())

-- | Create a triggerable 'Event'.  Whenever the resulting function is called,
-- the resulting 'Event' will fire at some point in the future.  Note that
-- this may not be synchronous.
{-# INLINEABLE newTriggerEvent #-}
newTriggerEvent :: TriggerEvent t m => m (Event t a, a -> IO ())
newTriggerEvent = do
  (e, fire) <- newTriggerEventWithOnComplete
  return (e, \a -> fire a $ return ())

-- | Like 'newTriggerEvent', but the callback itself takes another callback,
-- to be invoked once the requested 'Event' occurrence has finished firing.
-- This allows synchronous operation.
{-# INLINEABLE newTriggerEventWithOnComplete #-}
newTriggerEventWithOnComplete :: TriggerEvent t m => m (Event t a, a -> IO () -> IO ())
newTriggerEventWithOnComplete = newTriggerEventWithSetup $ \_ -> return $ return ()

-- | Like 'newTriggerEventWithSetup', for a source that only fires the 'Event'
-- between setup and teardown.
{-# INLINEABLE newEventWithLazyTriggerWithOnComplete #-}
newEventWithLazyTriggerWithOnComplete :: TriggerEvent t m => ((a -> IO () -> IO ()) -> IO (IO ())) -> m (Event t a)
newEventWithLazyTriggerWithOnComplete = fmap fst . newTriggerEventWithSetup

instance TriggerEvent t m => TriggerEvent t (ReaderT r m) where
  newTriggerEventWithSetup = lift . newTriggerEventWithSetup

instance TriggerEvent t m => TriggerEvent t (StateT s m) where
  newTriggerEventWithSetup = lift . newTriggerEventWithSetup

instance TriggerEvent t m => TriggerEvent t (Strict.StateT s m) where
  newTriggerEventWithSetup = lift . newTriggerEventWithSetup

instance TriggerEvent t m => TriggerEvent t (MaybeT m) where
  newTriggerEventWithSetup = lift . newTriggerEventWithSetup
