{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | This module provides 'PerformEventT', the standard implementation of
-- 'PerformEvent'.
module Reflex.PerformEvent.Base
  ( PerformEventT (..)
  , FireCommand (..)
  , runFireCommand
  , hostPerformEventTAndRead
  , hostPerformEventT
  ) where

import Control.Monad (void)
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Exception
import Control.Monad.Fix
import Control.Monad.Primitive
import Control.Monad.Reader
import Control.Monad.Ref
import Data.Coerce
import Data.Dependent.Map (DMap)
import qualified Data.Dependent.Map as DMap
import Data.Dependent.Sum
import Data.Functor.Identity
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Semigroup as S

import Reflex.Adjustable.Class
import Reflex.Class
import Reflex.Host.Class
import Reflex.PerformEvent.Class
import Reflex.Requester.Base
import Reflex.Requester.Class

#if !MIN_VERSION_base(4,18,0)
import Control.Monad.Identity
#endif

-- | Run a frame at /t/ in which the given occurrences happen, then the frames
-- at /t+1/, /t+2/, ... that 'performEvent' causes. The read function runs in
-- each of these frames and passes its observation on to the next one. The loop
-- stops when the read function returns 'Left', and then the actions of the
-- 'performEvent' occurrences at that time or later don't run.
--
-- The list must not contain a trigger twice (see
-- 'Reflex.Host.Class.hostFrameAndRead').
newtype FireCommand t m = FireCommand
  { runFireCommandAndRead
      :: forall exit observation
       . [DSum (EventTrigger t) Identity]
      -> observation
      -> (observation -> ReadPhase m (Either exit observation))
      -> m (Either exit observation)
  }

-- | Like 'runFireCommandAndRead', but without reading any events.
runFireCommand :: MonadReflexHost t m => FireCommand t m -> [DSum (EventTrigger t) Identity] -> m ()
runFireCommand fireCommand triggers = void $ runFireCommandAndRead fireCommand triggers () (\_ -> pure $ Right ())

-- | Provides a basic implementation of 'PerformEvent'.  Note that, despite the
-- name, 'PerformEventT' is not an instance of 'MonadTrans'.
newtype PerformEventT t m a = PerformEventT {unPerformEventT :: RequesterT t (HostFrame t) Identity (HostFrame t) a}

deriving instance ReflexHost t => Functor (PerformEventT t m)
deriving instance ReflexHost t => Applicative (PerformEventT t m)
deriving instance ReflexHost t => Monad (PerformEventT t m)
deriving instance ReflexHost t => MonadFix (PerformEventT t m)
deriving instance (ReflexHost t, MonadIO (HostFrame t)) => MonadIO (PerformEventT t m)
deriving instance (ReflexHost t, MonadException (HostFrame t)) => MonadException (PerformEventT t m)
deriving instance (ReflexHost t, Monoid a) => Monoid (PerformEventT t m a)
deriving instance (ReflexHost t, S.Semigroup a) => S.Semigroup (PerformEventT t m a)
deriving instance (ReflexHost t, MonadCatch (HostFrame t)) => MonadCatch (PerformEventT t m)
deriving instance (ReflexHost t, MonadThrow (HostFrame t)) => MonadThrow (PerformEventT t m)
deriving instance (ReflexHost t, MonadMask (HostFrame t)) => MonadMask (PerformEventT t m)

instance (PrimMonad (HostFrame t), ReflexHost t) => PrimMonad (PerformEventT t m) where
  type PrimState (PerformEventT t m) = PrimState (HostFrame t)
  primitive = PerformEventT . lift . primitive

instance (Monad (HostFrame t), ReflexHost t, Ref m ~ Ref IO) => PerformEvent t (PerformEventT t m) where
  type Performable (PerformEventT t m) = HostFrame t
  {-# INLINEABLE performEvent_ #-}
  performEvent_ = PerformEventT . requesting_
  {-# INLINEABLE performEvent #-}
  performEvent = PerformEventT . requestingIdentity

instance ReflexHost t => Adjustable t (PerformEventT t m) where
  runWithReplace outerA0 outerA' = PerformEventT $ runWithReplaceRequesterTWith f (coerce outerA0) (coerceEvent outerA')
    where
      f :: HostFrame t a -> Event t (HostFrame t b) -> RequesterT t (HostFrame t) Identity (HostFrame t) (a, Event t b)
      f a0 a' = do
        result0 <- lift a0
        result' <- requestingIdentity a'
        return (result0, result')
  traverseIntMapWithKeyWithAdjust f outerDm0 outerDm' = PerformEventT $ traverseIntMapWithKeyWithAdjustRequesterTWith (defaultAdjustIntBase traverseIntMapPatchWithKey) patchIntMapNewElementsMap mergeIntIncremental (\k v -> unPerformEventT $ f k v) (coerce outerDm0) (coerceEvent outerDm')
  traverseDMapWithKeyWithAdjust f outerDm0 outerDm' = PerformEventT $ traverseDMapWithKeyWithAdjustRequesterTWith (defaultAdjustBase traversePatchDMapWithKey) mapPatchDMap weakenPatchDMapWith patchMapNewElementsMap mergeMapIncremental (\k v -> unPerformEventT $ f k v) (coerce outerDm0) (coerceEvent outerDm')
  traverseDMapWithKeyWithAdjustWithMove f outerDm0 outerDm' = PerformEventT $ traverseDMapWithKeyWithAdjustRequesterTWith (defaultAdjustBase traversePatchDMapWithMoveWithKey) mapPatchDMapWithMove weakenPatchDMapWithMoveWith patchMapWithMoveNewElementsMap mergeMapIncrementalWithMove (\k v -> unPerformEventT $ f k v) (coerce outerDm0) (coerceEvent outerDm')

defaultAdjustBase
  :: forall t v v2 k' p
   . (Monad (HostFrame t), Reflex t)
  => ((forall a. k' a -> v a -> HostFrame t (v2 a)) -> p k' v -> HostFrame t (p k' v2))
  -> (forall a. k' a -> v a -> HostFrame t (v2 a))
  -> DMap k' v
  -> Event t (p k' v)
  -> RequesterT t (HostFrame t) Identity (HostFrame t) (DMap k' v2, Event t (p k' v2))
defaultAdjustBase traversePatchWithKey f' dm0 dm' = do
  result0 <- lift $ DMap.traverseWithKey f' dm0
  result' <- requestingIdentity $ ffor dm' $ traversePatchWithKey f'
  return (result0, result')

defaultAdjustIntBase
  :: forall t v v2 p
   . (Monad (HostFrame t), Reflex t)
  => ((IntMap.Key -> v -> HostFrame t v2) -> p v -> HostFrame t (p v2))
  -> (IntMap.Key -> v -> HostFrame t v2)
  -> IntMap v
  -> Event t (p v)
  -> RequesterT t (HostFrame t) Identity (HostFrame t) (IntMap v2, Event t (p v2))
defaultAdjustIntBase traversePatchWithKey f' dm0 dm' = do
  result0 <- lift $ IntMap.traverseWithKey f' dm0
  result' <- requestingIdentity $ ffor dm' $ traversePatchWithKey f'
  return (result0, result')

instance ReflexHost t => MonadReflexCreateTrigger t (PerformEventT t m) where
  {-# INLINEABLE newFanEventWithTrigger #-}
  newFanEventWithTrigger f = PerformEventT $ lift $ newFanEventWithTrigger f
  {-# INLINEABLE newLazyEventWithTrigger #-}
  newLazyEventWithTrigger = PerformEventT . lift . newLazyEventWithTrigger
  {-# INLINEABLE newEventWithTrigger #-}
  newEventWithTrigger = PerformEventT $ lift newEventWithTrigger

-- | Run a 'PerformEventT' action at t₀, then the frames that its
-- 'performEvent' occurrences cause.
--
-- The actions of the 'performEvent' occurrences at t₀ run in the build action
-- of the frame at t₁, and their results occur at t₁. This repeats at t₂, t₃,
-- ... until a time at which the 'performEvent' input events don't occur. The
-- read function reads each of these frames, starting at t₀, and can stop the
-- loop by returning 'Left'.
--
-- Returns the action's result, the result of @useBuildResult@, the last
-- result of the read function and a 'FireCommand' for the frames after that.
{-# INLINEABLE hostPerformEventTAndRead #-}
hostPerformEventTAndRead
  :: forall t m a b exit observation
   . MonadReflexHost t m
  => PerformEventT t m a
  -> (a -> HostFrame t b)
  -- ^ @useBuildResult@ runs in the build action at t₀, for example to
  -- 'subscribeEvent' to the action's result.
  -> observation
  -> (b -> observation -> ReadPhase m (Either exit observation))
  -> m (a, b, Either exit observation, FireCommand t m)
hostPerformEventTAndRead performEventAction useBuildResult initialObservation observeFrame = do
  (response, responseTrigger) <- newEventAndTrigger
  let readFrame
        :: forall exit' observation'
         . EventHandle t (RequesterData (HostFrame t))
        -> (observation' -> ReadPhase m (Either exit' observation'))
        -> observation'
        -> ReadPhase m (Either exit' observation', Maybe (RequesterData (HostFrame t)))
      readFrame performRequestsHandle observe observation = do
        exitOrObservation <- observe observation
        performRequests <- readEvent performRequestsHandle
        pure (exitOrObservation, performRequests)
      runPerformFrames
        :: forall exit' observation'
         . EventHandle t (RequesterData (HostFrame t))
        -> (observation' -> ReadPhase m (Either exit' observation'))
        -> (Either exit' observation', Maybe (RequesterData (HostFrame t)))
        -> m (Either exit' observation')
      runPerformFrames _ _ (Left exit, _) = pure $ Left exit
      runPerformFrames _ _ (Right observation, Nothing) = pure $ Right observation
      runPerformFrames performRequestsHandle observe (Right observation, Just performRequests) =
        runPerformFrames performRequestsHandle observe =<< do
          hostFrameAndRead $ do
            responses <- traverseRequesterData (fmap Identity) performRequests
            pure ([responseTrigger :=> Identity responses], readFrame performRequestsHandle observe observation)
  (a, b, performRequestsHandle, buildFrameRead) <-
    hostFrameAndRead $ do
      (result, performRequestsEvent) <- runRequesterT (unPerformEventT performEventAction) response
      performRequestsHandle' :: EventHandle t (RequesterData (HostFrame t)) <- subscribeEvent performRequestsEvent
      b' <- useBuildResult result
      pure ([], (,,,) result b' performRequestsHandle' <$> readFrame performRequestsHandle' (observeFrame b') initialObservation)
  buildFrameObservation <- runPerformFrames performRequestsHandle (observeFrame b) buildFrameRead
  pure
    ( a
    , b
    , buildFrameObservation
    , FireCommand $ \triggers observation observe ->
        runPerformFrames performRequestsHandle observe =<< fireEventsAndRead triggers (readFrame performRequestsHandle observe observation)
    )

-- | Like 'hostPerformEventTAndRead', but without reading the resulting frames.
{-# INLINEABLE hostPerformEventT #-}
hostPerformEventT
  :: forall t m a
   . MonadReflexHost t m
  => PerformEventT t m a
  -> m (a, FireCommand t m)
hostPerformEventT performEventAction = do
  (a, _, _, fireCommand) <- hostPerformEventTAndRead performEventAction (const $ pure ()) () (\_ _ -> pure $ Right ())
  pure (a, fireCommand)

instance ReflexHost t => MonadSample t (PerformEventT t m) where
  {-# INLINEABLE sample #-}
  sample = PerformEventT . lift . sample

instance ReflexHost t => MonadHold t (PerformEventT t m) where
  {-# INLINEABLE hold #-}
  hold v0 v' = PerformEventT $ lift $ hold v0 v'
  {-# INLINEABLE holdDyn #-}
  holdDyn v0 v' = PerformEventT $ lift $ holdDyn v0 v'
  {-# INLINEABLE holdIncremental #-}
  holdIncremental v0 v' = PerformEventT $ lift $ holdIncremental v0 v'
  {-# INLINEABLE buildDynamic #-}
  buildDynamic getV0 v' = PerformEventT $ lift $ buildDynamic getV0 v'
  {-# INLINEABLE headE #-}
  headE = PerformEventT . lift . headE
  {-# INLINEABLE now #-}
  now = PerformEventT . lift $ now

instance (MonadRef (HostFrame t), ReflexHost t) => MonadRef (PerformEventT t m) where
  type Ref (PerformEventT t m) = Ref (HostFrame t)
  {-# INLINEABLE newRef #-}
  newRef = PerformEventT . lift . newRef
  {-# INLINEABLE readRef #-}
  readRef = PerformEventT . lift . readRef
  {-# INLINEABLE writeRef #-}
  writeRef r = PerformEventT . lift . writeRef r

instance (MonadAtomicRef (HostFrame t), ReflexHost t) => MonadAtomicRef (PerformEventT t m) where
  {-# INLINEABLE atomicModifyRef #-}
  atomicModifyRef r = PerformEventT . lift . atomicModifyRef r
