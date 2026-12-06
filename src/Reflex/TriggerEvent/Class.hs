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
  -- | Create an 'Event' and a function that gives it occurrences. The function
  -- takes the value and an @onComplete@ action. The event occurs at a later
  -- time, in a frame that the host runs, and @onComplete@ runs after that
  -- frame.
  --
  -- The setup callback gets the same function. Setup and teardown work as in
  -- 'Reflex.Host.Class.newEventWithTrigger'.
  newTriggerEventWithSetup :: ((a -> IO () -> IO ()) -> IO (IO ())) -> m (Event t a, a -> IO () -> IO ())

-- | Like 'newTriggerEventWithOnComplete', without the @onComplete@ action.
{-# INLINEABLE newTriggerEvent #-}
newTriggerEvent :: TriggerEvent t m => m (Event t a, a -> IO ())
newTriggerEvent = do
  (e, fire) <- newTriggerEventWithOnComplete
  return (e, \a -> fire a $ return ())

-- | Like 'newTriggerEventWithSetup', without a setup callback.
{-# INLINEABLE newTriggerEventWithOnComplete #-}
newTriggerEventWithOnComplete :: TriggerEvent t m => m (Event t a, a -> IO () -> IO ())
newTriggerEventWithOnComplete = newTriggerEventWithSetup $ \_ -> return $ return ()

-- | Like 'newTriggerEventWithSetup', but returns only the 'Event'.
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
