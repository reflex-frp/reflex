{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}

-- | This module defines 'TriggerEventT', the standard implementation of
-- 'TriggerEvent'.
module Reflex.TriggerEvent.Base
  ( TriggerEventT (..)
  , runTriggerEventT
  , askEnqueueTriggerInvocations
  , TriggerInvocation (..)
  , TriggerQueueEntry (..)
  ) where

import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Exception
import Control.Monad.Fix
import Control.Monad.Primitive
import Control.Monad.Reader
import Control.Monad.Ref
import Data.Coerce
import Data.Dependent.Sum
import Data.IORef (mkWeakIORef, newIORef)
import qualified Data.Semigroup as S

#if !MIN_VERSION_base(4,18,0)
import Control.Applicative (liftA2)
import Data.Monoid ((<>))
#endif

import Reflex.Adjustable.Class
import Reflex.Class
import Reflex.Host.Class
import Reflex.PerformEvent.Class
import Reflex.TriggerEvent.Class

-- | The value of an occurrence, and an action to run after the frame in which
-- it occurs.
data TriggerInvocation a = TriggerInvocation a (IO ())

-- | What a call of a trigger function or of 'markEnded' queues.
data TriggerQueueEntry t
  = TriggerQueueOccurrence (DSum (EventTrigger t) TriggerInvocation)
  | TriggerQueueEnd (IO ())

-- | A basic implementation of 'TriggerEvent'.
newtype TriggerEventT t m a = TriggerEventT {unTriggerEventT :: ReaderT ([TriggerQueueEntry t] -> IO ()) m a}
  deriving (Applicative, Functor, Monad, MonadAsyncException, MonadCatch, MonadException, MonadFix, MonadIO, MonadMask, MonadThrow)

-- | Run a 'TriggerEventT' action. The function gets the entries of each call
-- of a trigger function or of 'markEnded', on the thread of that call, and
-- should queue them for the thread that runs the frames. That thread must run
-- a 'TriggerQueueEnd' action after the frame that fires the occurrences queued
-- before it, since the event ends at the start of the next frame.
runTriggerEventT :: TriggerEventT t m a -> ([TriggerQueueEntry t] -> IO ()) -> m a
runTriggerEventT = runReaderT . unTriggerEventT

instance MonadTrans (TriggerEventT t) where
  {-# INLINEABLE lift #-}
  lift = TriggerEventT . lift

instance PrimMonad m => PrimMonad (TriggerEventT t m) where
  type PrimState (TriggerEventT t m) = PrimState m
  {-# INLINEABLE primitive #-}
  primitive = lift . primitive

instance PerformEvent t m => PerformEvent t (TriggerEventT t m) where
  type Performable (TriggerEventT t m) = Performable m
  {-# INLINEABLE performEvent_ #-}
  performEvent_ e = lift $ performEvent_ e
  {-# INLINEABLE performEvent #-}
  performEvent e = lift $ performEvent e

instance MonadReflexCreateTrigger t m => MonadReflexCreateTrigger t (TriggerEventT t m) where
  {-# INLINEABLE newFanEventWithTrigger #-}
  newFanEventWithTrigger f = lift $ newFanEventWithTrigger f
  {-# INLINEABLE newLazyEventWithTrigger #-}
  newLazyEventWithTrigger = lift . newLazyEventWithTrigger
  {-# INLINEABLE newEventWithTrigger #-}
  newEventWithTrigger = lift newEventWithTrigger

instance (MonadReflexCreateTrigger t m, MonadIO m) => TriggerEvent t (TriggerEventT t m) where
  {-# INLINEABLE newTriggerableEvent #-}
  newTriggerableEvent = do
    enqueue <- askEnqueueTriggerInvocations
    (e, rootTrigger, endEvent) <- lift newEventWithTrigger
    let end = enqueue [TriggerQueueEnd endEvent]
    -- Once the trigger function is unreachable the event can't occur again,
    -- so we end it.
    triggerWeakKey <- liftIO $ newIORef ()
    _ <- liftIO $ mkWeakIORef triggerWeakKey end
    let triggerOccurrence a onComplete = do
          enqueue [TriggerQueueOccurrence $ rootTrigger :=> TriggerInvocation a onComplete]
          touch triggerWeakKey
    pure $ TriggerableEvent e triggerOccurrence end
  {-# INLINEABLE newLazyTriggerableEvent #-}
  newLazyTriggerableEvent setup = do
    enqueue <- askEnqueueTriggerInvocations
    let fireWith rootTrigger a onComplete = enqueue [TriggerQueueOccurrence $ rootTrigger :=> TriggerInvocation a onComplete]
    (e, rootTrigger, endEvent) <- lift $ newLazyEventWithTrigger $ setup . fireWith
    pure $ TriggerableEvent e (fireWith rootTrigger) (enqueue [TriggerQueueEnd endEvent])

instance MonadRef m => MonadRef (TriggerEventT t m) where
  type Ref (TriggerEventT t m) = Ref m
  {-# INLINEABLE newRef #-}
  newRef = lift . newRef
  {-# INLINEABLE readRef #-}
  readRef = lift . readRef
  {-# INLINEABLE writeRef #-}
  writeRef r = lift . writeRef r

instance MonadAtomicRef m => MonadAtomicRef (TriggerEventT t m) where
  {-# INLINEABLE atomicModifyRef #-}
  atomicModifyRef r = lift . atomicModifyRef r

instance MonadSample t m => MonadSample t (TriggerEventT t m) where
  {-# INLINEABLE sample #-}
  sample = lift . sample

instance MonadHold t m => MonadHold t (TriggerEventT t m) where
  {-# INLINEABLE hold #-}
  hold v0 v' = lift $ hold v0 v'
  {-# INLINEABLE holdDyn #-}
  holdDyn v0 v' = lift $ holdDyn v0 v'
  {-# INLINEABLE holdIncremental #-}
  holdIncremental v0 v' = lift $ holdIncremental v0 v'
  {-# INLINEABLE buildDynamic #-}
  buildDynamic a0 = lift . buildDynamic a0
  {-# INLINEABLE headE #-}
  headE = lift . headE
  {-# INLINEABLE now #-}
  now = lift now

instance Adjustable t m => Adjustable t (TriggerEventT t m) where
  {-# INLINEABLE runWithReplace #-}
  runWithReplace (TriggerEventT a0) a' = TriggerEventT $ runWithReplace a0 (coerceEvent a')
  {-# INLINEABLE traverseIntMapWithKeyWithAdjust #-}
  traverseIntMapWithKeyWithAdjust f dm0 dm' = TriggerEventT $ traverseIntMapWithKeyWithAdjust (coerce . f) dm0 dm'
  {-# INLINEABLE traverseDMapWithKeyWithAdjust #-}
  traverseDMapWithKeyWithAdjust f dm0 dm' = TriggerEventT $ traverseDMapWithKeyWithAdjust (coerce . f) dm0 dm'
  {-# INLINEABLE traverseDMapWithKeyWithAdjustWithMove #-}
  traverseDMapWithKeyWithAdjustWithMove f dm0 dm' = TriggerEventT $ traverseDMapWithKeyWithAdjustWithMove (coerce . f) dm0 dm'

-- TODO: Monoid and Semigroup can likely be derived once ReaderT has them.
instance (Monoid a, Applicative m) => Monoid (TriggerEventT t m a) where
  mempty = pure mempty
  mappend = (<>)

instance (S.Semigroup a, Applicative m) => S.Semigroup (TriggerEventT t m a) where
  (<>) = liftA2 (S.<>)

-- | Retrieve the function that 'runTriggerEventT' got.
askEnqueueTriggerInvocations :: Monad m => TriggerEventT t m ([TriggerQueueEntry t] -> IO ())
askEnqueueTriggerInvocations = TriggerEventT ask
