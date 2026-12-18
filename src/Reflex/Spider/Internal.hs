{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wunused-binds #-}

-- | This module is the implementation of the 'Spider' 'Reflex' engine.  It uses
-- a graph traversal algorithm to propagate 'Event's and 'Behavior's.
module Reflex.Spider.Internal
  ( module Reflex.Spider.Internal
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad hiding (forM, forM_, mapM, mapM_)
import Control.Monad.Catch (MonadCatch, MonadMask, MonadThrow)
import Control.Monad.Exception
import qualified Control.Monad.Fail as MonadFail
import Control.Monad.Fix
import Control.Monad.IO.Class
import Control.Monad.Primitive
import Control.Monad.Reader.Class
import Control.Monad.Ref
import Data.Align
import Data.Coerce
import Data.Dependent.Map (DMap)
import qualified Data.Dependent.Map as DMap
import Data.Dependent.Sum (DSum (..))
import Data.Foldable hiding (concat, elem, sequence_)
import Data.Functor.Constant
import Data.Functor.Misc
import Data.Functor.Product
import Data.GADT.Compare
import Data.IORef
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.Kind (Type)
import Data.Maybe hiding (catMaybes, mapMaybe)
import Data.Proxy
import Data.These
import Data.Traversable
import Data.Type.Equality ((:~:) (Refl))
import GHC.Exts hiding (build, toList)
import GHC.IO (IO (..))
import GHC.IORef (IORef (..))
import GHC.STRef (STRef (..))
import GHC.Weak (Weak (..))

import Control.Monad.ReaderIO
#if MIN_VERSION_base(4,13,0)
import GHC.IORef (atomicModifyIORef'_)
#endif
import GHC.Stack
import System.IO.Unsafe
import System.Mem.Weak
import Unsafe.Coerce
import Witherable (Filterable (..), mapMaybe)

#if !MIN_VERSION_base(4,18,0)
import Control.Applicative (liftA2)
import Control.Monad.Identity hiding (forM, forM_, mapM, mapM_)
import Control.Monad.Fail (MonadFail)
import Data.List (isPrefixOf)
import Data.Monoid (mempty, (<>))
#else
import Control.Monad.Identity
#endif

#ifdef MIN_VERSION_semialign
#if MIN_VERSION_these(0,8,0)
import Data.These.Combinators (justThese)
#endif
#if MIN_VERSION_semialign(1,1,0)
import Data.Zip (Zip (..))
#endif
#endif

import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Tree (Forest, Tree (..), drawForest)

#ifdef DEBUG_HIDE_INTERNALS
import Data.List (isPrefixOf)
#endif

import Data.Patch
import qualified Data.Patch.DMapWithMove as PatchDMapWithMove
import Data.Profunctor.Unsafe (( #. ), (.#))
import Data.Reflection
import Data.Some (Some (Some))
import Data.Type.Coercion
import Prelude hiding (filter)

import Data.WeakBag (WeakBag (..))
import qualified Data.WeakBag as WeakBag
import qualified Reflex.Class
import qualified Reflex.Class as R
import qualified Reflex.Host.Class

#ifdef DEBUG_TRACE_EVENTS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stderr)
import Data.List (isPrefixOf)
#endif

import Reflex.Spider.DebugFlags
import Reflex.Spider.Height
import Reflex.Spider.LinkCutTree

-- TODO stdout might not be the best channel for debug output
debugStrLn :: String -> IO ()
debugStrLn = putStrLn

#ifdef DEBUG_TRACE_EVENTS
withStackOneLine :: (BS8.ByteString -> a) -> a
withStackOneLine expr = unsafePerformIO $ do
  stack <- currentCallStack
  return (expr . BS8.pack  . unwords . dropInternal . reverse $ stack)
    where dropInternal = filterStack "Reflex.Spider.Internal"

printCallSite :: BS8.ByteString -> IO ()
printCallSite callSite = unless (BS8.null callSite) $ BS8.hPutStrLn stderr callSite

#else

{-# INLINE withStackOneLine #-}
withStackOneLine :: (() -> a) -> a
withStackOneLine expr = expr ()

{-# INLINE printCallSite #-}
printCallSite :: () -> IO ()
printCallSite _ = pure ()

#endif

#ifdef DEBUG
#define DEBUG_NODEIDS
#endif

debugEnabled :: Bool
#ifdef DEBUG
debugEnabled = True
#else
debugEnabled = False
#endif

debugPropagate :: Bool
debugInvalidateHeight :: Bool
debugInvalidate :: Bool

#ifdef DEBUG

#ifdef DEBUG_TRACE_PROPAGATION
debugPropagate = True
#else
debugPropagate = False
#endif

#ifdef DEBUG_TRACE_HEIGHT
debugInvalidateHeight = True
#else
debugInvalidateHeight = False
#endif

#ifdef DEBUG_TRACE_INVALIDATION
debugInvalidate = True
#else
debugInvalidate = False
#endif

class HasNodeId a where
  getNodeId :: a -> NodeId

instance HasNodeId (CachedSubscribed x subscribers a) where
  getNodeId = _cachedSubscribed_nodeId

instance HasNodeId (Hold x p) where
  getNodeId = holdNodeId

instance HasNodeId (SwitchSubscribed x a) where
  getNodeId = switchSubscribedNodeId

instance HasNodeId (CoincidenceSubscribed x a) where
  getNodeId = coincidenceSubscribedNodeId

instance HasNodeId (RootSubscribed x a) where
  getNodeId = rootSubscribedNodeId

instance HasNodeId (Pull x a) where
  getNodeId = pullNodeId

{-# INLINE showNodeId #-}
showNodeId :: HasNodeId a => a -> String
showNodeId = showNodeId' . getNodeId

showNodeId' :: NodeId -> String
showNodeId' = ("#"<>) . show

-- | The indentation depth of trace messages.
type TraceDepthRef = IORef Int

newTraceDepthRef :: IO TraceDepthRef
newTraceDepthRef = newIORef 0

#else

debugPropagate = False
debugInvalidateHeight = False
debugInvalidate = False

-- This must be inline, or error messages will cause memory leaks due to retaining the node in question
{-# INLINE showNodeId #-}
showNodeId :: a -> String
showNodeId _ = ""

{-# INLINE showNodeId' #-}
showNodeId' :: NodeId -> String
showNodeId' _ = ""

type TraceDepthRef = ()

{-# INLINE newTraceDepthRef #-}
newTraceDepthRef :: IO TraceDepthRef
newTraceDepthRef = pure ()

#endif

#ifdef DEBUG_NODEIDS
type NodeId = Int

{-# NOINLINE nextNodeIdRef #-}
nextNodeIdRef :: IORef Int
nextNodeIdRef = unsafePerformIO $ newIORef 1

newNodeId :: IO NodeId
newNodeId = atomicModifyIORef' nextNodeIdRef $ \n -> (succ n, n)
#else
type NodeId = ()

{-# INLINE newNodeId #-}
newNodeId :: IO NodeId
newNodeId = pure ()
#endif

debugOccurrence :: Applicative m => String -> Maybe a -> m ()
debugOccurrence message = \case
  Just _ -> error message
  Nothing -> pure ()

--------------------------------------------------------------------------------
-- EventSubscription
--------------------------------------------------------------------------------

-- NB: Once you subscribe to an Event, you must always hold on the the WHOLE EventSubscription you get back
-- If you do not retain the subscription, you may be prematurely unsubscribed from the parent event.

-- Why do we use Any here, instead of just giving _eventSubscription_retained an
-- existential type? Sadly, GHC does not currently know how to unbox types
-- with existentially quantified fields. So instead we just coerce values
-- to type Any on the way in. Since we never coerce them back, this is
-- perfectly safe.
data EventSubscription x = EventSubscription
  { _eventSubscription_unsubscribe :: !(IO ())
  , _eventSubscription_retained :: {-# NOUNPACK #-} !Any
  , _eventSubscription_node :: {-# NOUNPACK #-} !(EventNode x)
  }

unsubscribe :: EventSubscription x -> IO ()
unsubscribe (EventSubscription u _ node) = do
  when debugFrame $
    readIORef (eventNodeHeightRef node) >>= \case
      DeadHeight -> error "unsubscribe from a node that has died"
      _ -> pure ()
  u

--------------------------------------------------------------------------------
-- Event
--------------------------------------------------------------------------------

newtype Event x a = Event {subscribeAndRead :: Subscriber x a -> EventM x (SubscribeResult x a)}

data SubscribeResult x a
  = SubscribeResult
      { subscribeSubscription :: EventSubscription x
      , subscribeOccurrence :: Maybe a
      }
  | -- | No more occurrences.
    EventDead

-- Rewrite rules for cached events
--
-- Before phase 1, the "expand" rules rewrite each cached primitive to
-- cacheEvent over its uncached event, and the other rules simplify the result.
-- From phase 1, the "contract" rules turn each remaining cacheEvent over an
-- uncached event back into the cached primitive, or into a fused primitive such
-- as pushSwitch when there is a pushCheap in between. cacheEvent, the uncached
-- events, the cached primitives and holdBehavior are not inlined before
-- phase 0, so that the rules can match them. fanG, fanInt and headE are only
-- in rules that are active before phase 1, so they are not inlined before
-- phase 1.
{-# RULES
"push/expand" [~1] forall f e. push f e = cacheEvent (pushCheap f e)
"switch/expand" [~1] forall b. switch b = cacheEvent (switchUncached b)
"coincidence/expand" [~1] forall e. coincidence e = cacheEvent (coincidenceUncached e)
"mergeInt/expand" [~1] forall d. mergeInt d = cacheEvent (mergeIntCheap d)
"mergeG/expand" [~1] forall (nt :: forall a. q a -> Event x (v a)) (d :: DynamicS x (PatchDMap k q)). mergeG nt d = cacheEvent (mergeCheap nt d)
"mergeWithMove/expand" [~1] forall (nt :: forall a. q a -> Event x (v a)) (d :: DynamicS x (PatchDMapWithMove k q)). mergeWithMove nt d = cacheEvent (mergeCheapWithMove nt d)
"cacheEvent/cacheEvent" [~1] forall e. cacheEvent (cacheEvent e) = cacheEvent e
"pushCheap/cacheEvent" [~1] forall f e. pushCheap f (cacheEvent e) = cacheEvent (pushCheap f e)
"pushCheap/pushCheap" [~1] forall f g e. pushCheap f (pushCheap g e) = pushCheap (composePush f g) e
"coincidenceUncached/cacheEvent" [~1] forall e. cacheEvent (coincidenceUncached (cacheEvent e)) = cacheEvent (coincidenceUncached e)
"pushCheap/coincidenceUncached/cacheEvent" [~1] forall f e. cacheEvent (pushCheap f (coincidenceUncached (cacheEvent e))) = cacheEvent (pushCheap f (coincidenceUncached e))
"fanG/cacheEvent" [~1] forall e. fanG (cacheEvent e) = fanG e
"fanInt/cacheEvent" [~1] forall e. fanInt (cacheEvent e) = fanInt e
"headE/cacheEvent" [~1] forall e. headE (cacheEvent e) = headE e
"holdBehavior/cacheEvent" [~1] forall v e. holdBehavior v (cacheEvent e) = holdBehavior v e
"push/contract" [1] forall f e. cacheEvent (pushCheap f e) = push f e
"switch/contract" [1] forall b. cacheEvent (switchUncached b) = switch b
"coincidence/contract" [1] forall e. cacheEvent (coincidenceUncached e) = coincidence e
"mergeInt/contract" [1] forall d. cacheEvent (mergeIntCheap d) = mergeInt d
"mergeG/contract" [1] forall (nt :: forall a. q a -> Event x (v a)) (d :: DynamicS x (PatchDMap k q)). cacheEvent (mergeCheap nt d) = mergeG nt d
"mergeWithMove/contract" [1] forall (nt :: forall a. q a -> Event x (v a)) (d :: DynamicS x (PatchDMapWithMove k q)). cacheEvent (mergeCheapWithMove nt d) = mergeWithMove nt d
"pushSwitch/contract" [1] forall f b. cacheEvent (pushCheap f (switchUncached b)) = pushSwitch f b
"pushCoincidence/contract" [1] forall f e. cacheEvent (pushCheap f (coincidenceUncached e)) = pushCoincidence f e
"pushMergeInt/contract" [1] forall f d. cacheEvent (pushCheap f (mergeIntCheap d)) = pushMergeInt f d
"pushMergeG/contract" [1] forall (f :: DMap k v -> EventM x (Maybe c)) (nt :: forall a. q a -> Event x (v a)) (d :: DynamicS x (PatchDMap k q)). cacheEvent (pushCheap f (mergeCheap nt d)) = pushMergeG f nt d
"pushMergeWithMove/contract" [1] forall (f :: DMap k v -> EventM x (Maybe c)) (nt :: forall a. q a -> Event x (v a)) (d :: DynamicS x (PatchDMapWithMove k q)). cacheEvent (pushCheap f (mergeCheapWithMove nt d)) = pushMergeWithMove f nt d
  #-}

-- | Used by the rule "pushCheap/pushCheap".
{-# INLINE composePush #-}
composePush :: (b -> EventM x (Maybe c)) -> (a -> EventM x (Maybe b)) -> a -> EventM x (Maybe c)
composePush f g a = g a >>= maybe (return Nothing) f

-- | Construct an 'Event' equivalent to that constructed by 'push', but with no
-- caching; if the computation function is very cheap, this is (much) more
-- efficient than 'push'
{-# INLINE [0] pushCheap #-}
pushCheap :: forall (x :: Type) a b. HasSpiderTimeline x => (a -> EventM x (Maybe b)) -> Event x a -> Event x b
pushCheap = pushCheapImpl

{-# INLINE pushCheapImpl #-}
pushCheapImpl :: forall (x :: Type) a b. HasSpiderTimeline x => (a -> EventM x (Maybe b)) -> Event x a -> Event x b
pushCheapImpl !f e = Event $ \sub -> do
  subscribeResult <-
    subscribeAndRead e
      $ debugSubscriber "push"
      $ sub
        { subscriberPropagate = \a -> do
            mb <- f a
            mapM_ (subscriberPropagate sub) mb
        }
  case subscribeResult of
    SubscribeResult subscription occ -> SubscribeResult subscription <$> maybe (return Nothing) f occ
    EventDead -> pure EventDead

-- | A subscriber that never triggers other 'Event's
{-# INLINE terminalSubscriber #-}
terminalSubscriber :: IO () -> (a -> EventM x ()) -> Subscriber x a
terminalSubscriber onParentDeath p =
  Subscriber
    { subscriberPropagate = p
    , subscriberParentHeightChanged = \change _ -> case change of
        ParentDied -> onParentDeath
        _ -> pure ()
    }

{-# INLINE ownHeightSubscriber #-}
ownHeightSubscriber :: IORef Height -> Subscriber x a -> IO () -> Subscriber x a
ownHeightSubscriber heightRef sub onParentDeath =
  sub
    { subscriberParentHeightChanged = \change height -> case change of
        ParentHeightInvalidated -> invalidateOwnHeight heightRef (subscriberInvalidateHeight sub)
        ParentHeightRecalculated -> recalculateOwnHeight heightRef (subscriberRecalculateHeight sub) (pure height)
        ParentDied -> onParentDeath
    }

data HeadESubscribed x a = HeadESubscribed
  { headESubscribedSubscribers :: {-# UNPACK #-} !(WeakBag (Subscriber x a))
  , headESubscribedParent :: !(EventSubscription x)
  , headESubscribedNode :: {-# NOUNPACK #-} !(EventNode x)
  }

-- | State of a 'headE' node, retains exactly what's needed for each phase.
data HeadEState x a
  = HeadEStateInitial (Event x a)
  | HeadEStateSubscribed !(HeadESubscribed x a)
  | HeadEStateOccurred {-# UNPACK #-} !(IORef (Maybe a)) !(SubscribersAfterOccurrence x a) {-# NOUNPACK #-} !(EventNode x)
  | HeadEStateDead

-- | Specialized implementation of 'Reflex.Class.slowHeadE'.
{-# NOINLINE [1] headE #-}
headE :: forall x m a. (HasSpiderTimeline x, Defer (SomeMergeInit x) m) => Event x a -> m (Event x a)
headE originalE = do
  stateRef <- liftIO $ newIORef (HeadEStateInitial originalE :: HeadEState x a)
  let subscribeUntilHead :: EventM x (HeadEState x a)
      subscribeUntilHead =
        liftIO (readIORef stateRef) >>= \case
          HeadEStateInitial parentEvent -> do
            subscribers <- liftIO WeakBag.empty
            node <- newEventNode (error "headE: height not yet known") (HeadENode stateRef) (whoCreatedIORef stateRef)
            let heightRef = eventNodeHeightRef node
                allSubscribers = bagSubscriber subscribers
                occurredState a = do
                  occurred <- occurrenceUntilCleared a
                  subscribersAfterOccurrence <- liftIO $ newIORef []
                  pure $ HeadEStateOccurred occurred subscribersAfterOccurrence node
                unsubscribeAndDeferDeath parentSubscription = do
                  unsubscribe parentSubscription
                  modifyIORef' (eventEnvNodesToMarkDeadAtEndOfFrame $ spiderEventEnv @x) . (:) $ do
                    HeadEStateOccurred _ subscribersAfterOccurrence _ <- readIORef stateRef
                    changeHeightToDeadAfterOccurrence node (subscriberParentDied allSubscribers) subscribersAfterOccurrence
                    writeIORef stateRef HeadEStateDead
                propagateFirstOccurrence a =
                  liftIO (readIORef stateRef) >>= \case
                    HeadEStateSubscribed subscribed -> do
                      liftIO . writeIORef stateRef =<< occurredState a
                      -- Propagating before unsubscribing can help avoid
                      -- teardown-then-revive when downstream would re-subscribe:
                      subscriberPropagate allSubscribers a
                      liftIO $ unsubscribeAndDeferDeath $ headESubscribedParent subscribed
                    HeadEStateOccurred {} | debugFrame -> error "headE: two occurrences in one frame"
                    _ -> pure ()
            subscribeResult <-
              subscribeAndRead parentEvent $
                ( ownHeightSubscriber heightRef allSubscribers $ do
                    writeIORef stateRef HeadEStateDead
                    changeHeightToDead node (subscriberParentDied allSubscribers)
                )
                  { subscriberPropagate = propagateFirstOccurrence
                  }
            newState <- case subscribeResult of
              SubscribeResult parentSubscription occ -> do
                liftIO $ writeIORef heightRef =<< eventSubscriptionHeight parentSubscription
                case occ of
                  Nothing ->
                    pure
                      $ HeadEStateSubscribed
                      $ HeadESubscribed
                        { headESubscribedSubscribers = subscribers
                        , headESubscribedParent = parentSubscription
                        , headESubscribedNode = node
                        }
                  Just a -> do
                    liftIO $ unsubscribeAndDeferDeath parentSubscription
                    occurredState a
              EventDead -> pure HeadEStateDead
            liftIO $ writeIORef stateRef newState
            pure newState
          alreadySubscribed -> pure alreadySubscribed
  defer $ SomeMergeInit $ void subscribeUntilHead
  pure $ Event $ \sub -> do
    liftIO $ touch stateRef
    state <-
      liftIO (readIORef stateRef) >>= \case
        HeadEStateInitial _ -> subscribeUntilHead
        alreadySubscribed -> pure alreadySubscribed
    case state of
      HeadEStateInitial _ -> error "headE in impossible HeadEStateInitial state"
      HeadEStateSubscribed subscribed -> liftIO $ do
        ticket <- WeakBag.insert sub $ headESubscribedSubscribers subscribed
        pure $
          SubscribeResult
            ( EventSubscription
                { _eventSubscription_unsubscribe = do
                    WeakBag.remove ticket
                    touch ticket
                , _eventSubscription_retained = toAny stateRef
                , _eventSubscription_node = headESubscribedNode subscribed
                }
            )
            Nothing
      HeadEStateOccurred occurred subscribersAfterOccurrence node -> liftIO $ subscribeUntilCleared occurred subscribersAfterOccurrence node sub
      HeadEStateDead -> pure EventDead

data SubscribedRecord r
  = NotSubscribed
  | SubscribingToParent
  | Subscribed {-# UNPACK #-} !(Weak r)
  | EventHasDied

-- | The record of a 'cacheEvent' or fan while it has subscribers. The
-- subscribers' type parameter is the content of an 'IORef', since GHC can't
-- unpack a field whose type is a type variable.
data CachedSubscribed x subscribers a = CachedSubscribed
  { _cachedSubscribed_subscribers :: {-# UNPACK #-} !(IORef subscribers)
  , _cachedSubscribed_nextSubscriberId :: {-# UNPACK #-} !(IORef Int)
  , _cachedSubscribed_parent :: {-# UNPACK #-} !(EventSubscription x)
  , _cachedSubscribed_occurrence :: {-# UNPACK #-} !(IORef (Maybe a))
  , _cachedSubscribed_nodeId :: {-# UNPACK #-} !NodeId
  }

-- TODO: more can be shared, look at usage sites of this function
occurrenceUntilCleared :: HasSpiderTimeline x => a -> EventM x (IORef (Maybe a))
occurrenceUntilCleared a = do
  occurred <- liftIO $ newIORef $ Just a
  scheduleClear occurred
  pure occurred

-- | 'now' and a fired 'headE' die at the end of the frame. We can optimize a
-- little by using a strongly referenced list of subscribers instead of a
-- 'WeakBag'.
type SubscribersAfterOccurrence x a = IORef [IORef (Maybe (Subscriber x a))]

{-# INLINE subscribeUntilCleared #-}
subscribeUntilCleared :: IORef (Maybe a) -> SubscribersAfterOccurrence x a -> EventNode x -> Subscriber x a -> IO (SubscribeResult x a)
subscribeUntilCleared occurred subscribersAfterOccurrence node sub =
  readIORef occurred >>= \case
    Nothing -> pure EventDead
    occ -> do
      entry <- newIORef $ Just sub
      modifyIORef' subscribersAfterOccurrence (entry :)
      let unsubscribeEntry = writeIORef entry Nothing
      pure $ SubscribeResult (EventSubscription unsubscribeEntry (toAny entry) node) occ

{-# INLINE changeHeightToDeadAfterOccurrence #-}
changeHeightToDeadAfterOccurrence
  :: HasSpiderTimeline x
  => EventNode x
  -> (Height -> IO ())
  -> SubscribersAfterOccurrence x a
  -> IO ()
changeHeightToDeadAfterOccurrence node notifyParentDied subscribersAfterOccurrence = do
  entries <- readIORef subscribersAfterOccurrence
  writeIORef subscribersAfterOccurrence []
  changeHeightToDead node $ \heightBeforeDeath -> do
    notifyParentDied heightBeforeDeath
    for_ entries $ readIORef >=> traverse_ (`subscriberParentDied` heightBeforeDeath)

nowSpiderEventM :: HasSpiderTimeline x => EventM x (R.Event (SpiderTimeline x) ())
nowSpiderEventM = SpiderEvent <$> now

now :: forall (x :: Type). HasSpiderTimeline x => EventM x (Event x ())
now = do
  nowRef <- asksEventEnv @x eventEnvNow
  liftIO (readIORef nowRef) >>= \case
    Nothing -> do
      nowE <- makeNow
      liftIO $ writeIORef nowRef (Just nowE)
      pure nowE
    Just nowE -> pure nowE

makeNow :: forall (x :: Type). HasSpiderTimeline x => EventM x (Event x ())
makeNow = do
  occurred <- occurrenceUntilCleared ()
  node <- newEventNode zeroHeight NowNode (return ["now"])
  subscribersAfterOccurrence <- liftIO $ newIORef []
  liftIO
    $ modifyIORef' (eventEnvNodesToMarkDeadAtEndOfFrame $ spiderEventEnv @x)
    $ (:)
    $ changeHeightToDeadAfterOccurrence node (\_ -> pure ()) subscribersAfterOccurrence
  return . Event $ liftIO . subscribeUntilCleared occurred subscribersAfterOccurrence node

-- | Construct an 'Event' whose value is guaranteed not to be recomputed
-- repeatedly
--
-- The cached primitives use cacheEventImpl and the Impl versions of the
-- uncached events, because the "push/contract" rule would rewrite the body of
-- push (@cacheEvent (pushCheap f e)@) into a call to push.
{-# NOINLINE [0] cacheEvent #-}
{-# SPECIALIZE cacheEvent :: Event Global a -> Event Global a #-}
cacheEvent :: forall x a. HasSpiderTimeline x => Event x a -> Event x a
cacheEvent = cacheEventImpl

{-# INLINE cacheEventImpl #-}
cacheEventImpl :: forall x a. HasSpiderTimeline x => Event x a -> Event x a
cacheEventImpl e =
  withStackOneLine $ \callSite -> Event $
    unsafePerformIO $ do
      recordRef :: IORef (SubscribedRecord (CachedSubscribed x (IntMap (Weak (Subscriber x a))) a)) <- newIORef NotSubscribed
      pure $ \sub ->
        {-# SCC "cacheEvent" #-}
        do
          liftIO $ printCallSite callSite
          subscribeCached "cacheEvent" recordRef e IntMap.empty (\nextId children -> bagSubscriber $ WeakBag nextId children) $ \subscribed -> liftIO $ do
            let fields = lazy subscribed -- see 'cachedSubscription' for 'lazy' reason
                subscribers = WeakBag (_cachedSubscribed_nextSubscriberId fields) (_cachedSubscribed_subscribers fields)
            ticket <- WeakBag.insert sub subscribers
            occ <- readIORef $ _cachedSubscribed_occurrence fields
            let removeSubscriber = do
                  WeakBag.remove ticket
                  touch ticket
            pure $ SubscribeResult (cachedSubscription "cacheEvent" recordRef subscribed removeSubscriber (WeakBag.isEmpty subscribers)) occ

{-# INLINE subscribeCached #-}
subscribeCached
  :: HasSpiderTimeline x
  => String
  -> IORef (SubscribedRecord (CachedSubscribed x subscribers a))
  -> Event x a
  -> subscribers
  -> (IORef Int -> IORef subscribers -> Subscriber x a)
  -> (CachedSubscribed x subscribers a -> EventM x (SubscribeResult x b))
  -> EventM x (SubscribeResult x b)
subscribeCached debugNote recordRef parent emptySubscribers subscribersSubscriber addSubscriber =
  liftIO (readIORef recordRef) >>= \case
    EventHasDied -> pure EventDead
    NotSubscribed -> buildRecord
    SubscribingToParent -> liftIO throwSubscriptionLoopException
    Subscribed weakRecord -> liftIO (deRefWeak weakRecord) >>= maybe buildRecord addSubscriber
  where
    buildRecord = do
      liftIO $ writeIORef recordRef SubscribingToParent
      nodeId <- liftIO newNodeId
      nextSubscriberIdRef <- liftIO $ newIORef 0
      subscribersRef <- liftIO $ newIORef emptySubscribers
      occRef <- liftIO $ newIORef Nothing
      subscribeResult <-
        subscribeAndRead parent
          $ debugSubscriber (debugNote <> showNodeId' nodeId)
          $ parentSubscriber occRef (subscribersSubscriber nextSubscriberIdRef subscribersRef)
      case subscribeResult of
        SubscribeResult parentSub occ -> do
          for_ occ $ setOccurrence debugNote occRef
          let !subscribed =
                CachedSubscribed
                  { _cachedSubscribed_subscribers = subscribersRef
                  , _cachedSubscribed_nextSubscriberId = nextSubscriberIdRef
                  , _cachedSubscribed_parent = parentSub
                  , _cachedSubscribed_occurrence = occRef
                  , _cachedSubscribed_nodeId = nodeId
                  }
          liftIO $ writeIORef recordRef . Subscribed =<< mkWeakPtrWithDebug subscribed debugNote
          addSubscriber subscribed
        EventDead -> EventDead <$ liftIO (writeIORef recordRef EventHasDied)
    parentSubscriber occRef sub =
      Subscriber
        { subscriberPropagate = \a -> do
            liftIO checkNotReleased
            setOccurrence debugNote occRef a
            subscriberPropagate sub a
        , subscriberParentHeightChanged = \change height -> do
            checkNotReleased
            case change of
              ParentDied -> writeIORef recordRef EventHasDied
              _ -> pure ()
            subscriberParentHeightChanged sub change height
        }
      where
        checkNotReleased =
          when debugFrame $ do
            released <-
              readIORef recordRef >>= \case
                Subscribed weakCurrent -> maybe False ((/= occRef) . _cachedSubscribed_occurrence) <$> deRefWeak weakCurrent
                EventHasDied -> pure False
                _ -> pure True
            when released $ error $ debugNote <> ": a node notifies the subscriber of a released record"

{-# INLINE cachedSubscription #-}
cachedSubscription
  :: String
  -> IORef (SubscribedRecord (CachedSubscribed x subscribers a))
  -> CachedSubscribed x subscribers a
  -> IO ()
  -> IO Bool
  -> EventSubscription x
cachedSubscription debugNote recordRef subscribed removeSubscriber hasNoSubscribers =
  EventSubscription
    { _eventSubscription_unsubscribe = do
        when debugFrame $ do
          holdsThisRecord <-
            readIORef recordRef >>= \case
              Subscribed weakCurrent -> maybe True ((== occRef) . _cachedSubscribed_occurrence) <$> deRefWeak weakCurrent
              _ -> pure False
          unless holdsThisRecord $ error $ debugNote <> ": the state does not hold the record of an unsubscribing subscriber"
        removeSubscriber
        noSubscribers <- hasNoSubscribers
        when noSubscribers $ do
          writeIORef recordRef NotSubscribed
          unsubscribeParent
    , _eventSubscription_retained = toAny subscribed
    , _eventSubscription_node = _eventSubscription_node parentSub
    }
  where
    -- 'lazy' stops GHC <= 9.0 from reboxing subscribed, so that
    -- '_eventSubscription_retained' keeps the key of the weak pointer in
    -- 'recordRef' alive.
    fields = lazy subscribed
    occRef = _cachedSubscribed_occurrence fields
    parentSub = _cachedSubscribed_parent fields
    -- Prevents reboxing of the unpacked parent subscription on every subscribe.
    unsubscribeParent = _eventSubscription_unsubscribe parentSub

eventRoot :: (GCompare k, HasSpiderTimeline x) => k a -> Root x k -> Event x a
eventRoot !k !r = Event $ liftIO . subscribeAndReadRoot k r

eventNever :: Event x a
eventNever = Event $ const $ pure EventDead

#if !MIN_VERSION_base(4,13,0)
-- | 'GHC.IORef.atomicModifyIORef'_', which base < 4.13 does not have.
atomicModifyIORef'_ :: IORef a -> (a -> a) -> IO (a, a)
atomicModifyIORef'_ ref f = atomicModifyIORef' ref $ \old -> let !new = f old in (new, (old, new))
#endif

{-# INLINE eventFan #-}
eventFan :: forall x map v a. (HasSpiderTimeline x, IsMap map) => MapKey map a -> Event x (map v) -> Fan x map v -> Event x (v a)
eventFan !k p (Fan !recordRef) = Event $ \sub ->
  subscribeCached "fan" recordRef p mapEmpty (const keySubscribers) $ \subscribed -> liftIO $ do
    let fields = lazy subscribed -- see 'cachedSubscription' for 'lazy' reason
        subscribersRef = _cachedSubscribed_subscribers fields
        nextIdRef = _cachedSubscribed_nextSubscriberId fields
    sub' <- evaluate sub
    -- Unlike the key map, the finalizer never changes the next id, so a plain
    -- read and write are enough.
    i <- readIORef nextIdRef
    writeIORef nextIdRef $! succ i
    let removeSubscriber (FanSubscribers s) =
          let remaining = IntMap.delete i s
          in if IntMap.null remaining then Nothing else Just (FanSubscribers remaining)
    w <- mkWeakPtr sub' $ Just $ void $ atomicModifyIORef'_ subscribersRef $ mapUpdate removeSubscriber k
    let !onlySubscriber = FanSubscribers $ IntMap.singleton i w
    void $ atomicModifyIORef'_ subscribersRef $ mapInsertWith (\_ (FanSubscribers s) -> FanSubscribers $ IntMap.insert i w s) k onlySubscriber
    currentOcc <- readIORef $ _cachedSubscribed_occurrence fields
    let removeKeySubscriber = do
          finalize w
          touch sub'
    pure $ SubscribeResult (cachedSubscription "fan" recordRef subscribed removeKeySubscriber (mapNull <$> readIORef subscribersRef)) $ mapLookup k =<< currentOcc
  where
    keySubscribers subscribersRef =
      Subscriber
        { subscriberPropagate = \a ->
            {-# SCC "traverseFan" #-}
            do
              subs <- liftIO $ readIORef subscribersRef
              tracePropagate (Proxy :: Proxy x) $ show (mapSize subs) <> " keys subscribed, " <> show (mapSize a) <> " keys firing"
              mapForIntersection_ subs a $ \(FanSubscribers s) v ->
                withIncreasedDepth (Proxy :: Proxy x) $ WeakBag.traverseWeakIntMap_ s $ \c -> subscriberPropagate c v
        , subscriberParentHeightChanged = \change height -> case change of
            ParentDied -> do
              subs <- readIORef subscribersRef
              writeIORef subscribersRef mapEmpty
              mapFor_ subs $ \(FanSubscribers s) -> WeakBag.traverseAndEmptyWeakIntMap_ s $ \c -> subscriberParentDied c height
            _ -> do
              subs <- readIORef subscribersRef
              mapFor_ subs $ \(FanSubscribers s) -> WeakBag.traverseWeakIntMap_ s $ \c -> subscriberParentHeightChanged c change height
        }

eventHold :: Hold x p -> Event x p
eventHold !h = Event $ subscribeHoldEvent h

eventDyn :: (HasSpiderTimeline x, Patch p) => Dyn x p -> Event x p
eventDyn !j = Event $ \sub -> getDynHold j >>= \h -> subscribeHoldEvent h sub

{-# INLINE subscribeCoincidenceInner #-}

-- | Returns Maybe Height where Nothing means the height was not raised to the
-- inner's height.
subscribeCoincidenceInner :: HasSpiderTimeline x => Event x a -> Height -> CoincidenceSubscribed x a -> EventM x (Maybe a, Maybe Height, Maybe (EventNode x))
subscribeCoincidenceInner inner outerHeight subscribed = do
  subscribeResult <- subscribeAndRead inner $ newSubscriberCoincidenceInner subscribed
  case subscribeResult of
    SubscribeResult subscription@(EventSubscription _ _ innerSubd) innerOcc -> do
      innerHeight <- liftIO $ getEventNodeHeight innerSubd
      let maybeRaised = raiseHeight outerHeight innerHeight
      defer $ SomeResetCoincidence subscription $ subscribed <$ maybeRaised
      return (innerOcc, maybeRaised, Just innerSubd)
    EventDead -> return (Nothing, Nothing, Nothing)

--------------------------------------------------------------------------------
-- Subscriber
--------------------------------------------------------------------------------

data Subscriber x a = Subscriber
  { subscriberPropagate :: !(a -> EventM x ())
  , subscriberParentHeightChanged :: !(ParentHeightChange -> Height -> IO ())
  }

-- One field for all three kinds of change keeps 'Subscriber' and its closures
-- small; these changes are rare next to propagation. The height is passed as a
-- separate argument so that notifications don't allocate.
data ParentHeightChange
  = -- | The height is the parent's height before the invalidation.
    ParentHeightInvalidated
  | -- | The height is the parent's new height.
    ParentHeightRecalculated
  | -- | The parent died. The height is its height before death.
    ParentDied

{-# INLINE subscriberInvalidateHeight #-}
subscriberInvalidateHeight :: Subscriber x a -> Height -> IO ()
subscriberInvalidateHeight sub = subscriberParentHeightChanged sub ParentHeightInvalidated

{-# INLINE subscriberRecalculateHeight #-}
subscriberRecalculateHeight :: Subscriber x a -> Height -> IO ()
subscriberRecalculateHeight sub = subscriberParentHeightChanged sub ParentHeightRecalculated

{-# INLINE subscriberParentDied #-}
subscriberParentDied :: Subscriber x a -> Height -> IO ()
subscriberParentDied sub = subscriberParentHeightChanged sub ParentDied

{-# INLINE newSubscriberCoincidenceOuter #-}
newSubscriberCoincidenceOuter :: forall x b. HasSpiderTimeline x => CoincidenceSubscribed x b -> Subscriber x (Event x b)
newSubscriberCoincidenceOuter subscribed =
  debugSubscriber ("SubscriberCoincidenceOuter" <> showNodeId subscribed) $
    Subscriber
      { subscriberPropagate = \a ->
          {-# SCC "traverseCoincidenceOuter" #-}
          do
            outerHeight <- liftIO $ readIORef $ coincidenceSubscribedHeight subscribed
            tracePropagate (Proxy :: Proxy x) $ "  outerHeight = " <> show outerHeight
            (occ, maybeRaisedToInnerHeight, maybeInnerSubd) <- subscribeCoincidenceInner a outerHeight subscribed
            tracePropagate (Proxy :: Proxy x) $ "  isJust occ = " <> show (isJust occ)
            tracePropagate (Proxy :: Proxy x) $ "  innerHeight = " <> show maybeRaisedToInnerHeight

            for_ maybeInnerSubd $ \innerSubd -> do
              liftIO $ writeIORef (coincidenceSubscribedInnerParent subscribed) $ Just innerSubd
              scheduleClear $ coincidenceSubscribedInnerParent subscribed
            case occ of
              Nothing ->
                for_ maybeRaisedToInnerHeight $ \innerHeight -> liftIO $ do
                  -- During event propagation heights have to stay valid, so invalidate and immediately recalculate
                  -- TODO: Why not delay?
                  invalidateOwnHeight (coincidenceSubscribedHeight subscribed) (invalidateCoincidenceSubscribers subscribed)
                  recalculateOwnHeight (coincidenceSubscribedHeight subscribed) (recalculateCoincidenceSubscribers subscribed) (pure innerHeight)
              Just o ->
                -- Since it's already firing, no need to adjust height
                subscriberPropagate (coincidenceSubscribedSubscriber subscribed) o
      , subscriberParentHeightChanged = coincidenceParentHeightChanged subscribed $ do
          writeIORef (coincidenceSubscribedOuterParent subscribed) Nothing
          changeHeightToDead (coincidenceSubscribedNode subscribed) (subscriberParentDied $ coincidenceSubscribedSubscriber subscribed)
      }

{-# INLINE newSubscriberCoincidenceInner #-}
newSubscriberCoincidenceInner :: forall x a. HasSpiderTimeline x => CoincidenceSubscribed x a -> Subscriber x a
newSubscriberCoincidenceInner subscribed =
  debugSubscriber ("SubscriberCoincidenceInner" <> showNodeId subscribed) $
    (coincidenceSubscribedSubscriber subscribed)
      { subscriberParentHeightChanged =
          coincidenceParentHeightChanged subscribed $ error "coincidence: the inner parent died"
      }

{-# INLINE coincidenceParentHeightChanged #-}
coincidenceParentHeightChanged :: CoincidenceSubscribed x a -> IO () -> ParentHeightChange -> Height -> IO ()
coincidenceParentHeightChanged subscribed onParentDeath change _ = case change of
  ParentHeightInvalidated -> invalidateCoincidenceHeight subscribed
  ParentHeightRecalculated -> recalculateCoincidenceHeight subscribed
  ParentDied -> onParentDeath

{-# INLINE bagSubscriber #-}
bagSubscriber :: forall x a. HasSpiderTimeline x => WeakBag (Subscriber x a) -> Subscriber x a
bagSubscriber subscribers =
  Subscriber
    { subscriberPropagate = \a ->
        withIncreasedDepth (Proxy :: Proxy x) $
          -- Note: in the following traversal, we do not visit nodes that are added to the list during our traversal; they are new events, which will necessarily have full information already, so there is no need to traverse them
          -- TODO: Should we check if nodes already have their values before propagating?  Maybe we're re-doing work
          WeakBag.traverse_ subscribers $
            \sub -> subscriberPropagate sub a
    , subscriberParentHeightChanged = \change height -> case change of
        ParentDied -> WeakBag.traverseAndEmpty_ subscribers $ \sub -> subscriberParentDied sub height
        _ -> WeakBag.traverse_ subscribers $ \sub -> subscriberParentHeightChanged sub change height
    }

--------------------------------------------------------------------------------
-- EventNode
--------------------------------------------------------------------------------

toAny :: a -> Any
toAny = unsafeCoerce

{- Note [Parent-change parents]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A node such as merge or switch has two kinds of parents. It occurs when one of
its current parents occurs. A parent-change parent doesn't make it occur, but
its occurrence changes the node's current parents:

\* switch: the update events of the holds that its behavior reads
  ('searchReadSet'), so it can have many.
\* merge: its change event, which adds and removes parents.
\* coincidence: its outer event, whose occurrence becomes the current parent
  until the end of the frame.
-}

data EventNode x = EventNode
  { eventNodeHeightRef :: {-# UNPACK #-} !(IORef Height)
  , eventNodeKind :: !(EventNodeKind x)
  , eventNodeMembership :: !(IORef (ReachabilityForestMembership x))
  , eventNodeWhoCreated :: !(IfDebugCycles (IO [String]))
  }

#ifdef DEBUG_CYCLES
type IfDebugCycles a = a

{-# INLINE ifDebugCycles #-}
ifDebugCycles :: a -> IfDebugCycles a
ifDebugCycles = id
#else
type IfDebugCycles a = ()

{-# INLINE ifDebugCycles #-}
ifDebugCycles :: a -> IfDebugCycles a
ifDebugCycles _ = ()
#endif

-- | Used by the root event search to to find a node's parents. These are only
-- the kind of nodes that have their own heightRef.
data EventNodeKind x where
  HeadENode :: !(IORef (HeadEState x a)) -> EventNodeKind x
  NowNode :: EventNodeKind x
  RootNode :: EventNodeKind x
  SwitchNode :: !(IORef (SwitchState x a)) -> !(Subscriber x a) -> EventNodeKind x
  CoincidenceNode :: !(IORef (Maybe (EventSubscription x))) -> !(IORef (Maybe (EventNode x))) -> EventNodeKind x
  MergeNode
    :: FoldableMap map
    => !(IORef (MergeChangeSubscription x))
    -> !(IORef (map s))
    -> MergeGetSubscription x s
    -> !(Subscriber x (map v))
    -> EventNodeKind x

{-# INLINE newEventNode #-}
newEventNode :: MonadIO m => Height -> EventNodeKind x -> IO [String] -> m (EventNode x)
newEventNode initialHeight kind whoCreatedNode = liftIO $ do
  heightRef <- newIORef initialHeight
  membershipRef <- newIORef $ case kind of
    RootNode -> RootEventNotInReachabilityForest
    _ -> NotInReachabilityForest unnumbered
  pure
    EventNode
      { eventNodeHeightRef = heightRef
      , eventNodeKind = kind
      , eventNodeMembership = membershipRef
      , eventNodeWhoCreated = ifDebugCycles whoCreatedNode
      }

-- | Like 'anyM' on the parents of the node (see Note [Parent-change parents]).
-- The parent-change parents are traversed first because if those connect to a
-- live root we want to know that asap.
anyParent :: HasSpiderTimeline x => EventNode x -> (EventNode x -> IO Bool) -> IO Bool
anyParent node predicate = case eventNodeKind node of
  HeadENode stateRef ->
    readIORef stateRef >>= \case
      HeadEStateSubscribed subscribed -> predicate $ _eventSubscription_node $ headESubscribedParent subscribed
      _ -> pure False
  NowNode -> pure False
  RootNode -> pure False
  -- See Note [Parent-change parents]
  SwitchNode stateRef _ ->
    readIORef stateRef >>= \case
      SwitchLive _ switchReadSetRef _ parent ->
        searchReadSet predicate switchReadSetRef ||^ predicate (_eventSubscription_node parent)
      SwitchWithDeadCurrentParent _ switchReadSetRef _ -> searchReadSet predicate switchReadSetRef
      SwitchDead -> pure False
      SwitchParentUnsubscribed -> pure False
  CoincidenceNode outerParentRef innerParentRef ->
    ( readIORef outerParentRef >>= \case
        Just outerParent -> predicate $ _eventSubscription_node outerParent
        Nothing -> pure False
    )
      ||^ ( readIORef innerParentRef >>= \case
              Nothing -> pure False
              Just innerNode -> predicate innerNode
          )
  -- Root searches run at the end of a frame, when every merge has subscribed
  -- to its change event.
  MergeNode changeSubscriptionRef parentsRef getParent _ ->
    ( readIORef changeSubscriptionRef >>= \case
        MergeChangeSubscribed changeSubscription -> predicate $ _eventSubscription_node changeSubscription
        _ -> pure False
    )
      ||^ (readIORef parentsRef >>= \parents -> mapAnyM parents (predicate . _eventSubscription_node . getParent))

-- | Whether the node is a candidate for the live root event search. Only merge
-- and switch nodes with a live parent-change event but with a dead current
-- event go in. (Only a cycle through their parent-change parents could be
-- keeping them marked alive.)
needsRootEventSearch :: EventNode x -> IO Bool
needsRootEventSearch node = case eventNodeKind node of
  SwitchNode stateRef _ ->
    readIORef stateRef >>= \case
      SwitchWithDeadCurrentParent {} -> pure True
      _ -> pure False
  MergeNode changeSubscriptionRef parentsRef _ _ ->
    readIORef changeSubscriptionRef >>= \case
      MergeChangeUnsubscribed -> pure False
      _ -> mapNull <$> readIORef parentsRef
  HeadENode _ -> pure False
  NowNode -> pure False
  RootNode -> pure False
  CoincidenceNode _ _ -> pure False

-- | Marks a root-event search candidate dead ('needsRootEventSearch') once no
-- root event reaches it.
markUnreachableNodeDead :: HasSpiderTimeline x => EventNode x -> IO ()
markUnreachableNodeDead node = case eventNodeKind node of
  SwitchNode stateRef sub ->
    readIORef stateRef >>= \case
      SwitchWithDeadCurrentParent _ _ weakInvalidator -> do
        -- Finalized so that 'invalidate' doesn't queue the switch while a
        -- subscription keeps its record alive.
        finalize weakInvalidator
        writeIORef stateRef SwitchDead
        changeHeightToDead node (subscriberParentDied sub)
      _ -> error "markUnreachableNodeDead: the switch has a current parent"
  MergeNode changeSubscriptionRef _ _ sub -> do
    writeIORef changeSubscriptionRef MergeChangeDead
    changeHeightToDead node (subscriberParentDied sub)
  _ -> error "markUnreachableNodeDead: only a switch or a merge can be a candidate"

{-# INLINE (||^) #-}
(||^) :: Monad m => m Bool -> m Bool -> m Bool
first ||^ second =
  first >>= \case
    True -> pure True
    False -> second

{-# INLINE whenM #-}
whenM :: Monad m => m Bool -> m () -> m ()
whenM condition action = condition >>= (`when` action)

getEventNodeHeight :: EventNode x -> IO Height
getEventNodeHeight node = readIORef $ eventNodeHeightRef node

{-# INLINE eventSubscriptionHeightRef #-}
eventSubscriptionHeightRef :: EventSubscription x -> IORef Height
eventSubscriptionHeightRef = eventNodeHeightRef . _eventSubscription_node

{-# INLINE eventSubscriptionHeight #-}
eventSubscriptionHeight :: EventSubscription x -> IO Height
eventSubscriptionHeight = readIORef . eventSubscriptionHeightRef

{-# INLINE unlessDead #-}
unlessDead :: MonadIO m => IORef Height -> a -> m a -> m a
unlessDead heightRef resultIfDead actionIfNotDead =
  liftIO (readIORef heightRef) >>= \case
    DeadHeight -> pure resultIfDead
    _ -> actionIfNotDead

#ifdef DEBUG_CYCLES
walkInvalidHeightParents :: HasSpiderTimeline x => EventNode x -> IO [EventNode x]
walkInvalidHeightParents s0 = do
  traversedRef <- newIORef []
  let loop s = do
        h <- readIORef $ eventNodeHeightRef s
        when (isUnmarkedInvalidHeight h) $ do
          writeIORef (eventNodeHeightRef s) $! invalidHeightBeingTraversed
          modifyIORef' traversedRef (s :)
          void $ anyParent s $ \parent -> False <$ loop parent
  loop s0
  subscribers <- readIORef traversedRef
  forM_ subscribers $ \s -> writeIORef (eventNodeHeightRef s) $! invalidHeight
  return subscribers
#endif

{-# INLINE subscribeHoldEvent #-}
subscribeHoldEvent :: Hold x p -> Subscriber x p -> EventM x (SubscribeResult x p)
subscribeHoldEvent h subscriber =
  liftIO (readIORef (holdState h)) >>= \case
    HoldConstant -> pure EventDead
    HoldLive e _ _ -> subscribeAndRead e subscriber

--------------------------------------------------------------------------------
-- Behavior
--------------------------------------------------------------------------------

newtype Behavior x a = Behavior {readBehaviorTracked :: BehaviorM x a}

behaviorHold :: Hold x p -> Behavior x (PatchTarget p)
behaviorHold !h = Behavior $ readHoldTracked h

-- | Unlike with hold, the Hold is the only subscriber of the input event, so
-- the rule "holdBehavior/cacheEvent" can drop a cacheEvent on it.
{-# INLINE [0] holdBehavior #-}
holdBehavior :: Defer (SomeHoldInit x) m => a -> Event x a -> m (Behavior x a)
holdBehavior v0 e = behaviorHold @_ @(Identity _) <$> hold v0 (coerce e)

behaviorConst :: a -> Behavior x a
behaviorConst !a = Behavior $ return a

behaviorPull :: Pull x a -> Behavior x a
behaviorPull !p = Behavior $ do
  val <- liftIO $ readIORef $ pullValue p
  case val of
    Just subscribed -> do
      trackRead (pullSubscribedInvalidators subscribed) $ ReadSetPull p
      liftIO $ touch $ pullSubscribedOwnInvalidator subscribed
      return $ pullSubscribedValue subscribed
    Nothing -> do
      i <- liftIO $ newInvalidatorPull p
      wi <- liftIO $ mkWeakPtrWithDebug i "InvalidatorPull"
      parentsRef <- liftIO $ newIORef ReadSetEmpty
      !holdInits <- asks behaviorEnvHoldInits
      a <- liftIO $ runBehaviorM (pullCompute p) $ BehaviorEnv (Just wi) (Just parentsRef) holdInits
      parents <- liftIO $ readIORef parentsRef
      invalidatorsRef <- liftIO $ newIORef emptyInvalidatorList
      let subscribed =
            PullSubscribed
              { pullSubscribedValue = a
              , pullSubscribedInvalidators = invalidatorsRef
              , pullSubscribedOwnInvalidator = i
              , pullSubscribedParents = parents
              }
      liftIO $ writeIORef (pullValue p) $ Just subscribed
      trackRead invalidatorsRef $ ReadSetPull p
      return a

behaviorDyn :: Patch p => Dyn x p -> Behavior x (PatchTarget p)
behaviorDyn !d = Behavior $ readHoldTracked =<< getDynHold d

{-# INLINE readHoldTracked #-}
readHoldTracked :: Hold x p -> BehaviorM x (PatchTarget p)
readHoldTracked h = do
  result <- liftIO $ readIORef $ holdValue h
  liftIO (readIORef (holdState h)) >>= \case
    HoldLive _ invalidators _ -> trackRead invalidators $ ReadSetHold h
    HoldConstant -> pure ()
  liftIO $ touch h -- Otherwise, if this gets inlined enough, the hold's parent reference may get collected
  return result

{-# INLINE trackRead #-}
trackRead :: IORef (InvalidatorList x) -> (BehaviorReadSet x -> BehaviorReadSet x) -> BehaviorM x ()
trackRead invalidatorsRef addToReadSet = do
  asks behaviorEnvInvalidator >>= mapM_ (liftIO . addInvalidatorAmortized invalidatorsRef)
  asks behaviorEnvParents >>= mapM_ (\r -> liftIO $ modifyIORef' r addToReadSet)

data InvalidatorList x = InvalidatorList
  { invalidatorListSize :: !Int
  , invalidatorListPruneAt :: !Int
  , invalidatorListElems :: ![Weak (Invalidator x)]
  }

emptyInvalidatorList :: InvalidatorList x
emptyInvalidatorList =
  InvalidatorList
    { invalidatorListSize = 0
    , invalidatorListPruneAt = invalidatorPruneThreshold
    , invalidatorListElems = []
    }

-- | Add invalidator weak ref to invalidator list, pruning finalized entries
-- once the list grows to its "prune at" size.
{-# INLINE addInvalidatorAmortized #-}
addInvalidatorAmortized :: IORef (InvalidatorList x) -> Weak (Invalidator x) -> IO ()
addInvalidatorAmortized ref weakInvalidator = do
  InvalidatorList listSize pruneAt weakInvalidators <- readIORef ref
  if listSize < pruneAt
    then writeIORef ref $! InvalidatorList (listSize + 1) pruneAt (weakInvalidator : weakInvalidators)
    else do
      (liveCount, liveInvalidators) <-
        foldrM
          ( \weakInvalidator' (!liveCount, liveInvalidators) ->
              ( \case
                  Just _ -> (liveCount + 1, weakInvalidator' : liveInvalidators)
                  Nothing -> (liveCount, liveInvalidators)
              )
                <$> deRefWeak weakInvalidator'
          )
          (0, [])
          weakInvalidators
      writeIORef ref $!
        InvalidatorList
          (liveCount + 1)
          (max invalidatorPruneThreshold (2 * liveCount))
          (weakInvalidator : liveInvalidators)

invalidatorPruneThreshold :: Int
invalidatorPruneThreshold = 100

{-# INLINEABLE readBehaviorUntracked #-}
readBehaviorUntracked :: Defer (SomeHoldInit x) m => Behavior x a -> m a
readBehaviorUntracked b = do
  holdInits <- getDeferralQueue
  liftIO $ runBehaviorM (readBehaviorTracked b) $ BehaviorEnv Nothing Nothing holdInits -- TODO: Specialize readBehaviorTracked to the Nothing and Just cases

--------------------------------------------------------------------------------
-- Dynamic
--------------------------------------------------------------------------------

type DynamicS x p = Dynamic x (PatchTarget p) p

data Dynamic x target p = Dynamic
  { dynamicCurrent :: !(Behavior x target)
  , dynamicUpdated :: Event x p -- This must be lazy; see the comment on HoldState --TODO: Would this let us eliminate `Dyn`?
  }

deriving instance HasSpiderTimeline x => Functor (Dynamic x target)

dynamicHold :: Hold x p -> DynamicS x p
dynamicHold !h =
  Dynamic
    { dynamicCurrent = behaviorHold h
    , dynamicUpdated = eventHold h
    }

dynamicConst :: PatchTarget p -> DynamicS x p
dynamicConst !a =
  Dynamic
    { dynamicCurrent = behaviorConst a
    , dynamicUpdated = eventNever
    }

dynamicDyn :: (HasSpiderTimeline x, Patch p) => Dyn x p -> DynamicS x p
dynamicDyn !d =
  Dynamic
    { dynamicCurrent = behaviorDyn d
    , dynamicUpdated = eventDyn d
    }

--------------------------------------------------------------------------------
-- Combinators
--------------------------------------------------------------------------------

data Hold x p
  = Hold
  { holdValue :: !(IORef (PatchTarget p))
  , holdState :: !(IORef (HoldState x p))
  , holdNodeId :: {-# UNPACK #-} !NodeId
  }

data HoldState x p
  = -- | The subscription to the event is Nothing until the hold's init runs.
    -- The event field must stay lazy, or holds cannot be defined before their
    -- input events.
    HoldLive (Event x p) !(IORef (InvalidatorList x)) !(Maybe (EventSubscription x))
  | -- | The updates event is dead.
    HoldConstant

-- | A statically allocated 'SpiderTimeline'
data Global

{-# NOINLINE globalSpiderTimelineEnv #-}
globalSpiderTimelineEnv :: SpiderTimelineEnv Global
globalSpiderTimelineEnv = unsafePerformIO unsafeNewSpiderTimelineEnv

-- | Stores all global data relevant to a particular Spider timeline; only one
-- value should exist for each type @x@
newtype SpiderTimelineEnv x = STE {unSTE :: SpiderTimelineEnv' x}

-- We implement SpiderTimelineEnv with a newtype wrapper so
-- we can get the coercions we want safely.
type role SpiderTimelineEnv nominal

data SpiderTimelineEnv' x = SpiderTimelineEnv
  { _spiderTimeline_lock :: {-# UNPACK #-} !(MVar ())
  , _spiderTimeline_eventEnv :: {-# UNPACK #-} !(EventEnv x)
  , _spiderTimeline_depth :: {-# UNPACK #-} !TraceDepthRef
  }
type role SpiderTimelineEnv' phantom

instance Eq (SpiderTimelineEnv x) where
  _ == _ = True -- Since only one exists of each type

instance GEq SpiderTimelineEnv where
  a `geq` b =
    if _spiderTimeline_lock (unSTE a) == _spiderTimeline_lock (unSTE b)
      then Just $ unsafeCoerce Refl -- This unsafeCoerce is safe because the same SpiderTimelineEnv can't have two different 'x' arguments
      else Nothing

data EventEnv x
  = EventEnv
  { eventEnvAssignments :: !(IORef [SomeAssignment x]) -- Needed for Subscribe
  , eventEnvHoldInits :: !(IORef [SomeHoldInit x]) -- Needed for Subscribe
  , eventEnvDynInits :: !(IORef [SomeDynInit x])
  , eventEnvMergeUpdates :: !(IORef [SomeMergeUpdate x])
  , eventEnvMergeInits :: !(IORef [SomeMergeInit x]) -- Needed for Subscribe
  , eventEnvClears :: !(IORef [Some Clear]) -- Needed for Subscribe
  , eventEnvRootClears :: !(IORef [Some RootClear])
  , eventEnvCurrentHeight :: !(IORef Height) -- Needed for Subscribe
  , eventEnvResetCoincidences :: !(IORef [SomeResetCoincidence x]) -- Needed for Subscribe
  , eventEnvQueuedRootRetirements :: !(IORef [IO ()]) -- Root retirements queued since the last frame
  , eventEnvOnEndCallbacks :: !(IORef [IO ()]) -- For events that died in this frame
  , eventEnvNodesToMarkDeadAtEndOfFrame :: !(IORef [IO ()]) -- For 'now' and fired 'headE' nodes. They run after every height change of the frame, so a node that dies has a valid height
  , eventEnvDelayedMerges :: !(IORef (HeightQueue (EventM x ())))
  , eventEnvNow :: !(IORef (Maybe (Event x ()))) -- The 'now' event of this frame, or 'Nothing' before the first call of 'now' in this frame
  , eventEnvRootEventSearch :: {-# NOUNPACK #-} !(RootEventSearchState x)
  }

data RootEventSearchState x = RootEventSearchState
  { rootEventSearchLastReachabilityTreeChildKey :: !(IORef ReachabilityTreeChildKey)
  , rootEventSearchNodesToRelink :: !(IORef [EventNode x])
  -- ^ Nodes that may have lost their path to a root event since the last
  -- 'markUnreachableNodesDead': a switch or merge outside the reachability
  -- forest that has no current parents left ('queueIfCandidate'), or a node in
  -- the forest that lost its reachability tree parent
  -- ('dropReachabilityTreeParent').
  , rootEventSearchUnreachableVertexCache :: !(IORef PreorderNumberIntervals)
  -- ^ The vertices of root event searches (nodes and read sets, see
  -- 'PreorderNumber') that aren't reached by any root event. Empty outside of
  -- 'withUnreachableVertexCache'.
  , rootEventSearchHighestPreorderNumber :: !(IORef PreorderNumber)
  , rootEventSearchPreorderNumberBeforeRunningSearch :: !(IORef PreorderNumber)
  -- ^ A vertex numbered higher than this was visited by the running search
  -- ('checkVisitedAndLowerLowLink').
  , rootEventSearchLowLinkOfVertexBeingVisited :: !(IORef PreorderNumber)
  -- ^ Tarjan's low link. 'numberVertexAndSearchParents' saves the caller's
  -- value and restores it combined with the callee's.
  }

{-# INLINE runEventM #-}
runEventM :: EventM x a -> IO a
runEventM = unEventM

{-# INLINE spiderEventEnv #-}
spiderEventEnv :: forall x. HasSpiderTimeline x => EventEnv x
spiderEventEnv = _spiderTimeline_eventEnv (unSTE (spiderTimeline :: SpiderTimelineEnv x))

{-# INLINE rootEventSearchState #-}
rootEventSearchState :: forall x. HasSpiderTimeline x => RootEventSearchState x
rootEventSearchState = eventEnvRootEventSearch $ spiderEventEnv @x

asksEventEnv :: forall x a. HasSpiderTimeline x => (EventEnv x -> a) -> EventM x a
asksEventEnv f = pure $ f $ spiderEventEnv @x

class MonadIO m => Defer a m where
  getDeferralQueue :: m (IORef [a])

{-# INLINE defer #-}
defer :: Defer a m => a -> m ()
defer a = do
  q <- getDeferralQueue
  liftIO $ modifyIORef' q (a :)

instance HasSpiderTimeline x => Defer (SomeAssignment x) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvAssignments

instance HasSpiderTimeline x => Defer (SomeHoldInit x) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvHoldInits

instance HasSpiderTimeline x => Defer (SomeDynInit x) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvDynInits

instance Defer (SomeHoldInit x) (BehaviorM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asks behaviorEnvHoldInits

instance HasSpiderTimeline x => Defer (SomeMergeUpdate x) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvMergeUpdates

instance HasSpiderTimeline x => Defer (SomeMergeInit x) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvMergeInits

{-# INLINE getCurrentHeight #-}
getCurrentHeight :: HasSpiderTimeline x => EventM x Height
getCurrentHeight = do
  heightRef <- asksEventEnv eventEnvCurrentHeight
  liftIO $ readIORef heightRef

{-# INLINE scheduleMerge #-}
scheduleMerge :: HasSpiderTimeline x => Height -> EventM x () -> EventM x ()
scheduleMerge height subscribed = do
  delayedRef <- asksEventEnv eventEnvDelayedMerges
  liftIO $ modifyIORef' delayedRef $ heightQueueInsert height subscribed

class HasSpiderTimeline x where
  -- | Retrieve the current SpiderTimelineEnv
  spiderTimeline :: SpiderTimelineEnv x

instance HasSpiderTimeline Global where
  spiderTimeline = globalSpiderTimelineEnv

putCurrentHeight :: HasSpiderTimeline x => Height -> EventM x ()
putCurrentHeight h = do
  heightRef <- asksEventEnv eventEnvCurrentHeight
  liftIO $ writeIORef heightRef $! h

instance HasSpiderTimeline x => Defer (Some Clear) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvClears

{-# INLINE scheduleClear #-}
scheduleClear :: Defer (Some Clear) m => IORef (Maybe a) -> m ()
scheduleClear r = defer $ Some $ Clear r

{-# INLINE setOccurrence #-}
setOccurrence :: HasSpiderTimeline x => String -> IORef (Maybe a) -> a -> EventM x ()
setOccurrence nodeName occRef a = do
  when debugFrame
    $ liftIO
    $ readIORef occRef >>= debugOccurrence (nodeName <> ": two occurrences in one frame")
  liftIO $ writeIORef occRef $ Just a
  scheduleClear occRef

instance HasSpiderTimeline x => Defer (Some RootClear) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvRootClears

{-# INLINE scheduleRootClear #-}
scheduleRootClear :: Defer (Some RootClear) m => IORef (DMap k Identity) -> m ()
scheduleRootClear r = defer $ Some $ RootClear r

instance HasSpiderTimeline x => Defer (SomeResetCoincidence x) (EventM x) where
  {-# INLINE getDeferralQueue #-}
  getDeferralQueue = asksEventEnv eventEnvResetCoincidences

-- Note: hold cannot examine its event until after the phase is over
{-# INLINE [1] hold #-}
hold :: (Patch p, Defer (SomeHoldInit x) m) => PatchTarget p -> Event x p -> m (Hold x p)
hold v0 e = do
  valRef <- liftIO $ newIORef v0
  invsRef <- liftIO $ newIORef emptyInvalidatorList
  stateRef <- liftIO $ newIORef $ HoldLive e invsRef Nothing
  nodeId <- liftIO newNodeId
  let h =
        Hold
          { holdValue = valRef
          , holdState = stateRef
          , holdNodeId = nodeId
          }
  defer $ SomeHoldInit h
  return h

data BehaviorReadSet x
  = ReadSetEmpty
  | forall p. ReadSetHold (Hold x p) !(BehaviorReadSet x)
  | forall a. ReadSetPull (Pull x a) !(BehaviorReadSet x)
  | -- | The read set of a pull, with the preorder number of its last visit
    -- ('searchReadSet').
    ReadSetWithPreorderNumber {-# UNPACK #-} !PreorderNumber !(BehaviorReadSet x)

data BehaviorEnv x = BehaviorEnv
  { behaviorEnvInvalidator :: !(Maybe (Weak (Invalidator x)))
  , behaviorEnvParents :: !(Maybe (IORef (BehaviorReadSet x)))
  , behaviorEnvHoldInits :: IORef [SomeHoldInit x]
  }

-- BehaviorM can sample behaviors
newtype BehaviorM x a = BehaviorM {unBehaviorM :: ReaderIO (BehaviorEnv x) a}
  deriving (Applicative, Functor, MonadFix, MonadIO, MonadReader (BehaviorEnv x))

instance Monad (BehaviorM x) where
  {-# INLINE (>>=) #-}
  BehaviorM x >>= f = BehaviorM $ x >>= unBehaviorM . f
#if !MIN_VERSION_base(4,13,0)
  {-# INLINE fail #-}
  fail s = BehaviorM $ fail s
#endif

data PullSubscribed x a
  = PullSubscribed
  { pullSubscribedValue :: !a
  , pullSubscribedInvalidators :: !(IORef (InvalidatorList x))
  , pullSubscribedOwnInvalidator :: !(Invalidator x)
  , pullSubscribedParents :: !(BehaviorReadSet x) -- Need to keep parent behaviors alive, or they won't let us know when they're invalidated
  }

-- | Searches the update events of the holds that a read set reaches, directly
-- or through pulls, until @predicate@ returns True. For a switch these are
-- its parent-change events.
--
-- A root event search can reach the read set of a pull on many paths (k levels
-- of pulls that each read the level below twice give 2^k), so the read set is a
-- vertex of the root event search of its own, and the search goes through it
-- once. The search writes the read set's preorder number into the pull's
-- 'PullSubscribed' ('ReadSetWithPreorderNumber'). A switch's read set needs no
-- number: the switch's node has one.
--
-- A pull that never changes again keeps the holds whose update events died,
-- so the search drops the constant holds from each read set in which
-- it passed one.
searchReadSet :: forall x. HasSpiderTimeline x => (EventNode x -> IO Bool) -> IORef (BehaviorReadSet x) -> IO Bool
searchReadSet predicate readSetRef = do
  passedConstantHoldRef <- newIORef False
  let searchParents = \case
        ReadSetEmpty -> pure False
        ReadSetHold h rest ->
          readIORef (holdState h) >>= \case
            HoldLive _ _ (Just subscription) -> predicate (_eventSubscription_node subscription) ||^ searchParents rest
            HoldConstant -> do
              writeIORef passedConstantHoldRef True
              searchParents rest
            -- A read of a 'Dyn' registers its hold before the hold's init, but
            -- root event searches run after 'runHoldInits', so only a search
            -- after a frame that an exception aborted gets here.
            HoldLive _ _ Nothing -> error "searchReadSet: reached a hold that has not been initialized"
        ReadSetPull parentPull rest -> searchPull parentPull ||^ searchParents rest
        ReadSetWithPreorderNumber _ rest -> searchParents rest
      searchPull :: Pull x a -> IO Bool
      searchPull parentPull =
        readIORef (pullValue parentPull) >>= \case
          Nothing
            | debugFrame -> error "searchReadSet: reached an invalidated pull"
            | otherwise -> pure True
          Just subscribed -> do
            let (preorderNumber, parents) = case pullSubscribedParents subscribed of
                  ReadSetWithPreorderNumber number rest -> (number, rest)
                  readSet -> (unnumbered, readSet)
                env = rootEventSearchState @x
            checkVisitedAndLowerLowLink env preorderNumber >>= \case
              True -> pure False
              False -> numberVertexAndSearchParents env $ \newNumber -> do
                let writeNumberedReadSet readSet =
                      writeIORef (pullValue parentPull) $ Just subscribed {pullSubscribedParents = ReadSetWithPreorderNumber newNumber readSet}
                writeNumberedReadSet parents
                searchAndDropConstantHolds writeNumberedReadSet parents
      -- @passedConstantHoldRef@ is for one read set, so the search of a
      -- pull's read set saves the value of the read set that contains the
      -- pull.
      searchAndDropConstantHolds writeReadSet parents = do
        passedInContainingReadSet <- readIORef passedConstantHoldRef
        writeIORef passedConstantHoldRef False
        found <- searchParents parents
        passedConstantHold <- readIORef passedConstantHoldRef
        when passedConstantHold $ writeReadSet =<< dropConstantHolds parents
        writeIORef passedConstantHoldRef passedInContainingReadSet
        pure found
  readIORef readSetRef >>= searchAndDropConstantHolds (writeIORef readSetRef)

dropConstantHolds :: BehaviorReadSet x -> IO (BehaviorReadSet x)
dropConstantHolds = \case
  ReadSetEmpty -> pure ReadSetEmpty
  ReadSetHold h rest ->
    readIORef (holdState h) >>= \case
      HoldConstant -> dropConstantHolds rest
      _ -> ReadSetHold h <$> dropConstantHolds rest
  ReadSetPull p rest -> ReadSetPull p <$> dropConstantHolds rest
  ReadSetWithPreorderNumber _ rest -> dropConstantHolds rest

data Pull x a
  = Pull
  { pullValue :: !(IORef (Maybe (PullSubscribed x a)))
  , pullCompute :: !(BehaviorM x a)
  , pullNodeId :: {-# UNPACK #-} !NodeId
  }

data Invalidator x
  = forall a. InvalidatorPull (Pull x a)
  | forall a. InvalidatorSwitch (SwitchSubscribed x a)

data RootSubscribed x a = RootSubscribed
  { rootSubscribedSubscribers :: {-# UNPACK #-} !(WeakBag (Subscriber x a))
  , rootSubscribedNodeId :: {-# UNPACK #-} !NodeId
  }

data RootKey x a = RootKey
  { rootKeySubscribed :: {-# UNPACK #-} !(Weak (RootSubscribed x a))
  , rootKeyTeardown :: {-# UNPACK #-} !(MVar (Maybe (IO ())))
  }

data Root x k
  = Root
  { rootOccurrence :: !(IORef (DMap k Identity)) -- The currently-firing occurrence of this event
  , rootSubscribed :: !(IORef (DMap k (RootKey x)))
  , rootInit :: !(IORef (RootInit x k))
  -- ^ The setup callback.
  , rootNode :: {-# NOUNPACK #-} !(EventNode x)
  }

newtype RootInit x k = RootInit (forall a. k a -> RootTrigger x a -> IO (IO ()))

retiredRootInit :: RootInit x k
retiredRootInit = RootInit $ \_ _ -> error "subscribeAndReadRoot: a retired root is being set up"

data SomeHoldInit x = forall p. Patch p => SomeHoldInit !(Hold x p)

data SomeDynInit x = forall p. Patch p => SomeDynInit !(Dyn x p)

data SomeMergeUpdate x = forall map v s. SomeMergeUpdate (EventM x [EventSubscription x]) (MergeSubscribed x map v s)

newtype SomeMergeInit x = SomeMergeInit {unSomeMergeInit :: EventM x ()}

-- EventM can do everything BehaviorM can, plus create holds
newtype EventM x a = EventM {unEventM :: IO a}
  deriving (Applicative, Functor, Monad, MonadAsyncException, MonadCatch, MonadException, MonadFix, MonadIO, MonadMask, MonadThrow)

newtype MergeSubscribedParent x a = MergeSubscribedParent {unMergeSubscribedParent :: EventSubscription x}

data MergeSubscribedParentWithMove x k a = MergeSubscribedParentWithMove
  { _mergeSubscribedParentWithMove_subscription :: !(EventSubscription x)
  , _mergeSubscribedParentWithMove_key :: !(IORef (k a))
  }

-- Separate from 'IsMap', so that the 'DMap' instance doesn't need 'GCompare'.
-- This makes the dictionary a static value.
class FoldableMap (map :: (i -> Type) -> Type) where
  mapNull :: map v -> Bool
  mapSize :: map v -> Int
  mapFor_ :: Monad m => map v -> (forall a. v a -> m ()) -> m ()
  mapAnyM :: Monad m => map v -> (forall a. v a -> m Bool) -> m Bool

class FoldableMap map => IsMap (map :: (i -> Type) -> Type) where
  type MapKey map :: i -> Type
  mapEmpty :: map v
  mapLookup :: MapKey map a -> map v -> Maybe (v a)
  mapInsert :: MapKey map a -> v a -> map v -> map v
  mapInsertLookup :: MapKey map a -> v a -> map v -> (Maybe (v a), map v)
  mapDeleteLookup :: MapKey map a -> map v -> (Maybe (v a), map v)
  mapInsertWith :: (v a -> v a -> v a) -> MapKey map a -> v a -> map v -> map v
  mapUpdate :: (v a -> Maybe (v a)) -> MapKey map a -> map v -> map v
  mapForIntersection_ :: Monad m => map v -> map w -> (forall a. v a -> w a -> m ()) -> m ()
  mapToList :: map v -> [DSum (MapKey map) v]
  mapFromDistinctAscList :: [DSum (MapKey map) v] -> map v

instance FoldableMap (DMap k) where
  mapNull = DMap.null
  mapSize = DMap.size
  mapFor_ m f = DMap.foldrWithKey (\_ v rest -> f v >> rest) (pure ()) m
  mapAnyM m f = DMap.foldrWithKey (\_ v rest -> f v ||^ rest) (pure False) m

instance GCompare k => IsMap (DMap k) where
  type MapKey (DMap k) = k
  mapEmpty = DMap.empty
  mapLookup = DMap.lookup
  mapInsert = DMap.insert
  mapInsertLookup k v m = (DMap.lookup k m, DMap.insert k v m)
  mapDeleteLookup k m = (DMap.lookup k m, DMap.delete k m)
  mapInsertWith = DMap.insertWith'
  mapUpdate = DMap.update
  mapForIntersection_ left right f =
    DMap.foldrWithKey (\_ (Pair v w) rest -> f v w >> rest) (pure ()) $
      DMap.intersectionWithKey (const Pair) left right
  mapToList = DMap.toList
  mapFromDistinctAscList = DMap.fromDistinctAscList

newtype IntMapOf a v = IntMapOf (IntMap (v a))

instance FoldableMap (IntMapOf a) where
  mapNull (IntMapOf m) = IntMap.null m
  mapSize (IntMapOf m) = IntMap.size m
  mapFor_ (IntMapOf m) f = traverse_ f m
  mapAnyM (IntMapOf m) f = IntMap.foldr (\v rest -> f v ||^ rest) (pure False) m

instance IsMap (IntMapOf a) where
  type MapKey (IntMapOf a) = Const2 Int a
  mapEmpty = IntMapOf IntMap.empty
  mapLookup (Const2 k) (IntMapOf m) = IntMap.lookup k m
  mapInsert (Const2 k) v (IntMapOf m) = IntMapOf $ IntMap.insert k v m
  mapInsertLookup (Const2 k) v (IntMapOf m) = IntMapOf <$> IntMap.insertLookupWithKey (\_ new _ -> new) k v m
  mapDeleteLookup (Const2 k) (IntMapOf m) = IntMapOf <$> IntMap.updateLookupWithKey (\_ _ -> Nothing) k m
  mapInsertWith f (Const2 k) v (IntMapOf m) = IntMapOf $ IntMap.insertWith f k v m
  mapUpdate f (Const2 k) (IntMapOf m) = IntMapOf $ IntMap.update f k m
  mapForIntersection_ (IntMapOf left) (IntMapOf right) f = traverse_ (uncurry f) $ IntMap.intersectionWith (,) left right
  mapToList (IntMapOf m) = (\(k, v) -> Const2 k :=> v) <$> IntMap.toList m
  mapFromDistinctAscList entries = IntMapOf $ IntMap.fromDistinctAscList $ fmap toPair entries
    where
      toPair :: forall b w. DSum (Const2 Int b) w -> (Int, w b)
      toPair (Const2 k :=> v) = (k, v)

newtype FanSubscribers x v a = FanSubscribers (IntMap (Weak (Subscriber x (v a))))

-- We don't re-use WeakBag in Fan so that we can get atomic modification of the entire key map.
newtype Fan x map v = Fan (IORef (SubscribedRecord (CachedSubscribed x (map (FanSubscribers x v)) (map v))))

{-# INLINE newFan #-}
newFan :: IO (Fan x map v)
newFan = Fan <$> newIORef NotSubscribed

data SwitchSubscribed x a
  = SwitchSubscribed
  { switchSubscribedNode :: {-# NOUNPACK #-} !(EventNode x)
  , switchSubscribedSubscriber :: !(Subscriber x a)
  , switchSubscribedOwnInvalidator :: !(IORef (Invalidator x))
  , switchSubscribedState :: !(IORef (SwitchState x a))
  , switchSubscribedNodeId :: {-# UNPACK #-} !NodeId
  }

switchSubscribedHeight :: SwitchSubscribed x a -> IORef Height
switchSubscribedHeight = eventNodeHeightRef . switchSubscribedNode

data SwitchState x a
  = SwitchLive !(Behavior x (Event x a)) !(IORef (BehaviorReadSet x)) !(Weak (Invalidator x)) !(EventSubscription x)
  | SwitchWithDeadCurrentParent !(Behavior x (Event x a)) !(IORef (BehaviorReadSet x)) !(Weak (Invalidator x))
  | SwitchDead
  | SwitchParentUnsubscribed

data CoincidenceSubscribed x a
  = CoincidenceSubscribed
  { coincidenceSubscribedNode :: {-# NOUNPACK #-} !(EventNode x)
  , coincidenceSubscribedSubscriber :: !(Subscriber x a)
  , coincidenceSubscribedOuterParent :: !(IORef (Maybe (EventSubscription x)))
  -- ^ 'Nothing' once the outer parent died or the coincidence was
  -- unsubscribed. From then on its height doesn't change.
  , coincidenceSubscribedInnerParent :: !(IORef (Maybe (EventNode x)))
  , coincidenceSubscribedNodeId :: {-# UNPACK #-} !NodeId
  }

coincidenceSubscribedHeight :: CoincidenceSubscribed x a -> IORef Height
coincidenceSubscribedHeight = eventNodeHeightRef . coincidenceSubscribedNode

{-# NOINLINE newInvalidatorSwitch #-}
newInvalidatorSwitch :: SwitchSubscribed x a -> IO (Invalidator x)
newInvalidatorSwitch subd = return $! InvalidatorSwitch subd

{-# NOINLINE newInvalidatorPull #-}
newInvalidatorPull :: Pull x a -> IO (Invalidator x)
newInvalidatorPull p = return $! InvalidatorPull p

instance HasSpiderTimeline x => Filterable (Event x) where
  mapMaybe f = push $ return . f

instance HasSpiderTimeline x => Align (Event x) where
  nil = eventNever
#if !MIN_VERSION_these(0, 8, 0)
  align ea eb = mapMaybe dmapToThese $ mergeG coerce $ dynamicConst $
     DMap.fromDistinctAscList [LeftTag :=> ea, RightTag :=> eb]
#endif

#if MIN_VERSION_these(0, 8, 0)
instance HasSpiderTimeline x => Semialign (Event x) where
  align ea eb = mapMaybe dmapToThese $ mergeG coerce $ dynamicConst $
     DMap.fromDistinctAscList [LeftTag :=> ea, RightTag :=> eb]
#ifdef MIN_VERSION_semialign
#if !MIN_VERSION_semialign(1,1,0)
  zip x y = mapMaybe justThese $ align x y
#endif
#endif
#endif

#ifdef MIN_VERSION_semialign
#if MIN_VERSION_semialign(1,1,0)
instance HasSpiderTimeline x => Zip (Event x) where
  zip x y = mapMaybe justThese $ align x y
#endif
#endif

data DynType x p
  = UnsafeDyn !(BehaviorM x (PatchTarget p), Event x p)
  | BuildDyn !(EventM x (PatchTarget p), Event x p)
  | HoldDyn {-# NOUNPACK #-} !(Hold x p)

newtype Dyn (x :: Type) p = Dyn {unDyn :: IORef (DynType x p)}

newMapDyn :: HasSpiderTimeline x => (a -> b) -> DynamicS x (Identity a) -> DynamicS x (Identity b)
newMapDyn f d = dynamicDyn $ unsafeBuildDynamic (fmap f $ readBehaviorTracked $ dynamicCurrent d) (Identity . f . runIdentity <$> dynamicUpdated d)

-- TODO: Avoid the duplication between this and R.zipDynWith
zipDynWith :: HasSpiderTimeline x => (a -> b -> c) -> DynamicS x (Identity a) -> DynamicS x (Identity b) -> DynamicS x (Identity c)
zipDynWith f da db =
  let eab = align (dynamicUpdated da) (dynamicUpdated db)
      ec = flip push eab $ \o -> do
        (a, b) <- case o of
          This (Identity a) -> do
            b <- readBehaviorUntracked $ dynamicCurrent db
            return (a, b)
          That (Identity b) -> do
            a <- readBehaviorUntracked $ dynamicCurrent da
            return (a, b)
          These (Identity a) (Identity b) -> return (a, b)
        return $ Just $ Identity $ f a b
  in dynamicDyn $ unsafeBuildDynamic (f <$> readBehaviorUntracked (dynamicCurrent da) <*> readBehaviorUntracked (dynamicCurrent db)) ec

buildDynamic :: (Defer (SomeDynInit x) m, Patch p) => EventM x (PatchTarget p) -> Event x p -> m (Dyn x p)
buildDynamic readV0 v' = do
  result <- liftIO $ newIORef $ BuildDyn (readV0, v')
  let !d = Dyn result
  defer $ SomeDynInit d
  return d

unsafeBuildDynamic :: BehaviorM x (PatchTarget p) -> Event x p -> Dyn x p
unsafeBuildDynamic readV0 v' =
  Dyn $ unsafePerformIO $ newIORef $ UnsafeDyn (readV0, v')

instance HasSpiderTimeline x => Functor (Event x) where
  fmap f = push $ return . Just . f

instance Functor (Behavior x) where
  fmap f = pull . fmap f . readBehaviorTracked

-- | See the comment at cacheEvent for why this is not
-- @cacheEvent (pushCheap f e)@.
{-# NOINLINE [0] push #-}
{-# SPECIALIZE push :: (a -> EventM Global (Maybe b)) -> Event Global a -> Event Global b #-}
push :: HasSpiderTimeline x => (a -> EventM x (Maybe b)) -> Event x a -> Event x b
push f e = cacheEventImpl (pushCheapImpl f e)

{-# NOINLINE [0] pushSwitch #-}
{-# SPECIALIZE pushSwitch :: (a -> EventM Global (Maybe b)) -> Behavior Global (Event Global a) -> Event Global b #-}
pushSwitch :: HasSpiderTimeline x => (a -> EventM x (Maybe b)) -> Behavior x (Event x a) -> Event x b
pushSwitch f b = cacheEventImpl (pushCheapImpl f (switchUncachedImpl b))

{-# NOINLINE [0] pushCoincidence #-}
{-# SPECIALIZE pushCoincidence :: (a -> EventM Global (Maybe c)) -> Event Global (R.Event (SpiderTimeline Global) a) -> Event Global c #-}
pushCoincidence :: HasSpiderTimeline x => (a -> EventM x (Maybe c)) -> Event x (R.Event (SpiderTimeline x) a) -> Event x c
pushCoincidence f e = cacheEventImpl (pushCheapImpl f (coincidenceUncachedImpl e))

{-# NOINLINE [0] pushMergeInt #-}
{-# SPECIALIZE pushMergeInt :: (IntMap a -> EventM Global (Maybe b)) -> DynamicS Global (PatchIntMap (Event Global a)) -> Event Global b #-}
pushMergeInt :: HasSpiderTimeline x => (IntMap a -> EventM x (Maybe b)) -> DynamicS x (PatchIntMap (Event x a)) -> Event x b
pushMergeInt f d = cacheEventImpl (pushCheapImpl f (mergeIntCheapImpl d))

{-# INLINE [0] pushMergeG #-}
pushMergeG
  :: forall k q x v c
   . (HasSpiderTimeline x, GCompare k)
  => (DMap k v -> EventM x (Maybe c))
  -> (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMap k q)
  -> Event x c
pushMergeG f nt d = cacheEventImpl (pushCheapImpl f (mergeCheapImpl nt d))

{-# INLINE [0] pushMergeWithMove #-}
pushMergeWithMove
  :: forall k q x v c
   . (HasSpiderTimeline x, GCompare k)
  => (DMap k v -> EventM x (Maybe c))
  -> (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMapWithMove k q)
  -> Event x c
pushMergeWithMove f nt d = cacheEventImpl (pushCheapImpl f (mergeCheapWithMoveImpl nt d))

{-# INLINEABLE pull #-}
pull :: BehaviorM x a -> Behavior x a
pull a = unsafePerformIO $ do
  ref <- newIORef Nothing
  nid <- newNodeId
  pure
    $ behaviorPull
    $ Pull
      { pullCompute = a
      , pullValue = ref
      , pullNodeId = nid
      }

{-# NOINLINE [0] switch #-}
{-# SPECIALIZE switch :: Behavior Global (Event Global a) -> Event Global a #-}
switch :: HasSpiderTimeline x => Behavior x (Event x a) -> Event x a
switch b = cacheEventImpl (switchUncachedImpl b)

{-# NOINLINE [0] switchUncached #-}
{-# SPECIALIZE switchUncached :: Behavior Global (Event Global a) -> Event Global a #-}
switchUncached :: forall x a. HasSpiderTimeline x => Behavior x (Event x a) -> Event x a
switchUncached = switchUncachedImpl

{-# INLINE switchUncachedImpl #-}
switchUncachedImpl :: forall x a. HasSpiderTimeline x => Behavior x (Event x a) -> Event x a
switchUncachedImpl b = Event $ \sub -> do
  stateRef <- liftIO $ newIORef $ error "switchUncached: current parent not yet subscribed"
  node <- newEventNode (error "switchUncached: height not yet known") (SwitchNode stateRef sub) (whoCreatedIORef stateRef)
  let heightRef = eventNodeHeightRef node
  invalidatorRef <- liftIO $ newIORef $ error "switchUncached: invalidator not yet created"
  readSetRef <- liftIO $ newIORef ReadSetEmpty
  nid <- liftIO newNodeId
  let !subscribed =
        SwitchSubscribed
          { switchSubscribedNode = node
          , switchSubscribedSubscriber =
              debugSubscriber ("SubscriberSwitch" <> showNodeId subscribed) $
                ownHeightSubscriber heightRef sub $
                  readIORef stateRef >>= \case
                    SwitchLive behavior switchReadSetRef weakInvalidator _ -> do
                      writeIORef stateRef $ SwitchWithDeadCurrentParent behavior switchReadSetRef weakInvalidator
                      parentsDied node
                    _ -> error "switch: a current parent died, but the switch's current parent had already died"
          , switchSubscribedOwnInvalidator = invalidatorRef
          , switchSubscribedState = stateRef
          , switchSubscribedNodeId = nid
          }
  liftIO $ writeIORef invalidatorRef =<< newInvalidatorSwitch subscribed
  holdInits <- getDeferralQueue
  (currentParent, weakInvalidator) <- liftIO $ readSwitchBehavior subscribed b readSetRef holdInits
  liftIO (readIORef readSetRef) >>= \case
    -- The behavior going into the switch is constant, so make the
    -- switch its current parent from now/save ourselves a node:
    ReadSetEmpty -> subscribeAndRead currentParent sub
    _ -> do
      parentResult <-
        liftIO $
          subscribeSwitchToCurrentParent subscribed b readSetRef weakInvalidator currentParent $
            \parent subscriber -> runEventM $ subscribeAndRead parent subscriber
      (height, parentOcc) <- liftIO $ case parentResult of
        SubscribeResult subscription parentOcc -> do
          parentHeight <- eventSubscriptionHeight subscription
          pure (parentHeight, parentOcc)
        EventDead -> do
          parentsReplaced node
          pure (zeroHeight, Nothing)
      liftIO $ writeIORef heightRef $! height
      pure $
        SubscribeResult
          ( EventSubscription
              { _eventSubscription_unsubscribe = do
                  latestWeakInvalidator <-
                    readIORef stateRef >>= \case
                      SwitchLive _ _ stateWeakInvalidator stateCurrentParent -> stateWeakInvalidator <$ unsubscribe stateCurrentParent
                      SwitchWithDeadCurrentParent _ _ stateWeakInvalidator -> pure stateWeakInvalidator
                      _ -> error "switch: unsubscribe from a switch that has died or unsubscribed"
                  finalize latestWeakInvalidator
                  writeIORef stateRef SwitchParentUnsubscribed
                  parentsReplaced node
              , _eventSubscription_retained = toAny subscribed
              , _eventSubscription_node = node
              }
          )
          parentOcc

{-# INLINE readSwitchBehavior #-}
readSwitchBehavior
  :: SwitchSubscribed x a
  -> Behavior x (Event x a)
  -> IORef (BehaviorReadSet x)
  -> IORef [SomeHoldInit x]
  -> IO (Event x a, Weak (Invalidator x))
readSwitchBehavior subscribed parentBehavior readSetRef holdInits = do
  i <- readIORef $ switchSubscribedOwnInvalidator subscribed
  wi <- mkWeakPtrWithDebug i "InvalidatorSwitch"
  writeIORef readSetRef ReadSetEmpty
  e <-
    runBehaviorM (readBehaviorTracked parentBehavior) $
      BehaviorEnv (Just wi) (Just readSetRef) holdInits
  pure (e, wi)

{-# INLINE subscribeSwitchToCurrentParent #-}
subscribeSwitchToCurrentParent
  :: SwitchSubscribed x a
  -> Behavior x (Event x a)
  -> IORef (BehaviorReadSet x)
  -> Weak (Invalidator x)
  -> Event x a
  -> (Event x a -> Subscriber x a -> IO (SubscribeResult x a))
  -> IO (SubscribeResult x a)
subscribeSwitchToCurrentParent subscribed parentBehavior readSetRef wi e subscribeToParent = do
  result <- subscribeToParent e $ switchSubscribedSubscriber subscribed
  writeIORef (switchSubscribedState subscribed) $! case result of
    SubscribeResult subscription _ -> SwitchLive parentBehavior readSetRef wi subscription
    EventDead -> SwitchWithDeadCurrentParent parentBehavior readSetRef wi
  pure result

-- The inner events on coincidence have the type of the Reflex instance, so that
-- the instance passes the outer event to coincidence without a coerce: the
-- rules that drop a cacheEvent on the outer event don't match through a cast.
{-# NOINLINE [0] coincidence #-}
{-# SPECIALIZE coincidence :: Event Global (R.Event (SpiderTimeline Global) a) -> Event Global a #-}
coincidence :: HasSpiderTimeline x => Event x (R.Event (SpiderTimeline x) a) -> Event x a
coincidence e = cacheEventImpl (coincidenceUncachedImpl e)

{-# NOINLINE [0] coincidenceUncached #-}
{-# SPECIALIZE coincidenceUncached :: Event Global (R.Event (SpiderTimeline Global) a) -> Event Global a #-}
coincidenceUncached :: forall x a. HasSpiderTimeline x => Event x (R.Event (SpiderTimeline x) a) -> Event x a
coincidenceUncached = coincidenceUncachedImpl

{-# INLINE coincidenceUncachedImpl #-}
coincidenceUncachedImpl :: forall x a. HasSpiderTimeline x => Event x (R.Event (SpiderTimeline x) a) -> Event x a
coincidenceUncachedImpl outer = Event $ \sub -> do
  outerParentRef <- liftIO $ newIORef $ error "coincidenceUncached: outer parent not yet subscribed"
  innerParentRef <- liftIO $ newIORef Nothing
  node <- newEventNode (error "coincidenceUncached: height not yet known") (CoincidenceNode outerParentRef innerParentRef) (whoCreatedIORef outerParentRef)
  let heightRef = eventNodeHeightRef node
  nid <- liftIO newNodeId
  let !subscribed =
        CoincidenceSubscribed
          { coincidenceSubscribedNode = node
          , coincidenceSubscribedSubscriber = sub
          , coincidenceSubscribedOuterParent = outerParentRef
          , coincidenceSubscribedInnerParent = innerParentRef
          , coincidenceSubscribedNodeId = nid
          }
  subscribeAndRead outer (coerce $ newSubscriberCoincidenceOuter subscribed) >>= \case
    EventDead -> pure EventDead
    SubscribeResult outerSubscription outerOcc -> do
      liftIO $ writeIORef outerParentRef $ Just outerSubscription
      outerHeight <- liftIO $ eventSubscriptionHeight outerSubscription
      (occ, height, mInnerSubd) <- case outerOcc of
        Nothing -> return (Nothing, outerHeight, Nothing)
        Just o -> do
          (occ, maybeRaisedToInnerHeight, maybeInnerSubd) <- subscribeCoincidenceInner (unSpiderEvent o) outerHeight subscribed
          return (occ, fromMaybe outerHeight maybeRaisedToInnerHeight, maybeInnerSubd)
      liftIO $ writeIORef heightRef $! height
      liftIO $ writeIORef innerParentRef mInnerSubd
      when (isJust mInnerSubd) $ scheduleClear innerParentRef
      pure $
        SubscribeResult
          ( EventSubscription
              { _eventSubscription_unsubscribe =
                  readIORef outerParentRef >>= \case
                    Just subscription -> do
                      unsubscribe subscription
                      writeIORef outerParentRef Nothing
                      parentsReplaced node
                    Nothing -> error "coincidence: unsubscribe from a coincidence that has died or unsubscribed"
              , _eventSubscription_retained = toAny subscribed
              , _eventSubscription_node = node
              }
          )
          occ

-- | Propagate root triggers and process delayed merges, then run the
-- given read action. Runs inside the single 'runFrame' of
-- 'runHostFrameFireAndRead', after the build and hold-init phases.
propagateAndRead :: forall x b. HasSpiderTimeline x => [DSum (RootTrigger x) Identity] -> EventM x b -> EventM x b
propagateAndRead roots after = do
  forM_ roots $ \(RootTrigger occRef subscribedRef k :=> occurrence@(Identity a)) -> do
    occBefore <- liftIO $ do
      occBefore <- readIORef occRef
      when debugFrame
        $ debugOccurrence "propagateAndRead: one trigger fired twice in one frame"
        $ DMap.lookup k occBefore
      writeIORef occRef $! DMap.insert k occurrence occBefore
      return occBefore
    when (DMap.null occBefore) $ scheduleRootClear occRef
    -- Retirement removes every key from 'rootSubscribed', so the trigger of a
    -- retired root propagates nothing.
    subscribed <- liftIO $ do
      entry <- DMap.lookup k <$> readIORef subscribedRef
      maybe (pure Nothing) (deRefWeak . rootKeySubscribed) entry
    for_ subscribed $ \s -> subscriberPropagate (bagSubscriber $ rootSubscribedSubscribers s) a
  delayedRef <- asksEventEnv eventEnvDelayedMerges
  let go = do
        delayed <- liftIO $ readIORef delayedRef
        case heightQueueNext delayed of
          Nothing -> return ()
          Just (currentHeight, cur, future) -> do
            tracePropagate (Proxy :: Proxy x) $ "Running height " <> show currentHeight
            putCurrentHeight currentHeight
            liftIO $ writeIORef delayedRef $! future
            sequence_ cur
            go
  go
  putCurrentHeight maxHeight
  after

newtype Clear a = Clear (IORef (Maybe a))

newtype RootClear k = RootClear (IORef (DMap k Identity))

data SomeAssignment x = forall a. SomeAssignment {-# UNPACK #-} !(IORef a) {-# UNPACK #-} !(IORef (InvalidatorList x)) a

debugFinalize :: Bool
debugFinalize = False

mkWeakPtrWithDebug :: a -> String -> IO (Weak a)
mkWeakPtrWithDebug x debugNote = do
  x' <- evaluate x
  mkWeakPtr x' $
    if debugFinalize
      then Just $ debugStrLn $ "finalizing: " <> debugNote
      else Nothing

type CanTrace x m = (HasSpiderTimeline x, MonadIO m)

#ifdef DEBUG

debugSubscriber :: forall x a. HasSpiderTimeline x => String -> Subscriber x a -> Subscriber x a
debugSubscriber description subscribed = Subscriber
  {
    subscriberPropagate = \m -> do
      tracePropagate (Proxy :: Proxy x) ("subscriberPropagate: " <> description)
      subscriberPropagate subscribed m
  , subscriberParentHeightChanged = \change height -> do
      let changeDescription = case change of
            ParentHeightInvalidated -> "invalidated, old = " <> show height
            ParentHeightRecalculated -> "recalculated, new = " <> show height
            ParentDied -> "parent died, height before death = " <> show height
      traceInvalidateHeight $ "subscriberParentHeightChanged: " <> description <> ", " <> changeDescription
      subscriberParentHeightChanged subscribed change height
      traceInvalidateHeight $ "subscriberParentHeightChanged: " <> description <> ", done"
  }


{-# INLINE withIncreasedDepth #-}
withIncreasedDepth :: forall proxy x m a. CanTrace x m => proxy x -> m a -> m a
withIncreasedDepth _ a = do
  liftIO $ modifyIORef' (_spiderTimeline_depth $ unSTE (spiderTimeline :: SpiderTimelineEnv x)) succ
  result <- a
  liftIO $ modifyIORef' (_spiderTimeline_depth $ unSTE (spiderTimeline :: SpiderTimelineEnv x)) pred
  return result

{-# INLINE tracePropagate #-}
tracePropagate :: (CanTrace x m) => proxy x -> String -> m ()
tracePropagate p = when debugPropagate . trace p

{-# INLINE traceInvalidate #-}
traceInvalidate :: String -> IO ()
traceInvalidate = when debugInvalidate . liftIO . debugStrLn

{-# INLINE traceInvalidateHeight #-}
traceInvalidateHeight :: String -> IO ()
traceInvalidateHeight = when debugInvalidateHeight . liftIO . debugStrLn

{-# INLINE trace #-}
trace :: (CanTrace x m) => proxy x ->  String -> m ()
trace p message = traceM p $ return message

{-# INLINE traceM #-}
traceM :: forall x proxy m. (CanTrace x m) => proxy x -> m String -> m ()
traceM _ getMessage = do
  message <- getMessage
  d <- liftIO $ readIORef $ _spiderTimeline_depth $ unSTE (spiderTimeline :: SpiderTimelineEnv x)
  liftIO $ debugStrLn $ replicate d ' ' <> message

#else

{-# INLINE withIncreasedDepth #-}
withIncreasedDepth :: proxy x -> m a -> m a
withIncreasedDepth _ = id

{-# INLINE tracePropagate #-}
tracePropagate :: (CanTrace x m) => proxy x -> String -> m ()
tracePropagate _ _ = return ()

{-# INLINE traceInvalidate #-}
traceInvalidate :: String -> IO ()
traceInvalidate _ = return ()

{-# INLINE traceInvalidateHeight #-}
traceInvalidateHeight :: String -> IO ()
traceInvalidateHeight _ = return ()

{-# INLINE debugSubscriber #-}
debugSubscriber :: String -> Subscriber x a -> Subscriber x a
debugSubscriber _ = id



{-# INLINE trace #-}
trace :: (CanTrace x m) => proxy x ->  String -> m ()
trace _ _ = return ()

{-# INLINE traceM #-}
traceM :: (CanTrace x m) => proxy x -> m String -> m ()
traceM _ _ = return ()

#endif

whoCreatedIORef :: IORef a -> IO [String]
whoCreatedIORef (IORef a) = whoCreated $! a

groupByHead :: Eq a => [NonEmpty a] -> [(a, NonEmpty [a])]
groupByHead = \case
  [] -> []
  (x :| xs) : t -> case groupByHead t of
    [] -> [(x, xs :| [])]
    l@((y, yss) : t')
      | x == y -> (x, xs `NonEmpty.cons` yss) : t'
      | otherwise -> (x, xs :| []) : l

listsToForest :: Eq a => [[a]] -> Forest a
listsToForest lists = buildForest <$> groupByHead (mapMaybe nonEmpty lists)
  where
    buildForest (a, lists') = Node a $ listsToForest $ toList lists'

showStacks :: [[String]] -> String
showStacks = drawForest . listsToForest . fmap (filterStack "Reflex.Spider.Internal")

filterStack :: String -> [String] -> [String]
#ifdef DEBUG_HIDE_INTERNALS
filterStack prefix = filter (not . (prefix `isPrefixOf`))
#else
filterStack _prefix = id
#endif

#ifdef DEBUG_CYCLES

newtype EventLoopException = EventLoopException [[String]]
instance Exception EventLoopException

instance Show EventLoopException where
  show (EventLoopException stacks) = "causality loop detected:\n" <> if all null stacks
    then "no location information, compile with profiling enabled for stack tree"
    else showStacks stacks

throwEventLoopException :: HasSpiderTimeline x => EventNode x -> IO a
throwEventLoopException subscribed = do
  nodesInvolvedInCycle <- walkInvalidHeightParents subscribed
  stacks <- forM nodesInvolvedInCycle eventNodeWhoCreated
  throwIO (EventLoopException stacks)

throwSubscriptionLoopException :: IO a
throwSubscriptionLoopException = throwIO (EventLoopException [])

#else

data EventLoopException = EventLoopException
instance Exception EventLoopException

instance Show EventLoopException where
  show EventLoopException = "causality loop detected: \n" <>
    "compile reflex with flag 'debug-cycles' and compile with profiling enabled for stack tree"

throwEventLoopException :: EventNode x -> IO a
throwEventLoopException _ = throwIO EventLoopException

throwSubscriptionLoopException :: IO a
throwSubscriptionLoopException = throwIO EventLoopException

#endif

-- | 'CoincidenceSubscribed' is present only when the coincidence raised its height while subscribing to the inner event.
data SomeResetCoincidence x = forall a. SomeResetCoincidence !(EventSubscription x) !(Maybe (CoincidenceSubscribed x a))

data SomeRaisedCoincidence x = forall a. SomeRaisedCoincidence (CoincidenceSubscribed x a)

runBehaviorM :: BehaviorM x a -> BehaviorEnv x -> IO a
runBehaviorM a = runReaderIO (unBehaviorM a)

{-# INLINE getDynHold #-}
getDynHold :: (Defer (SomeHoldInit x) m, Patch p) => Dyn x p -> m (Hold x p)
getDynHold d = do
  mh <- liftIO $ readIORef $ unDyn d
  case mh of
    HoldDyn h -> return h
    UnsafeDyn (readV0, v') -> do
      holdInits <- getDeferralQueue
      v0 <- liftIO $ runBehaviorM readV0 $ BehaviorEnv Nothing Nothing holdInits
      hold' v0 v'
    BuildDyn (readV0, v') -> do
      v0 <- liftIO $ runEventM readV0
      hold' v0 v'
  where
    hold' v0 v' = do
      h <- hold v0 v'
      liftIO $ writeIORef (unDyn d) $ HoldDyn h
      return h

subscribeAndReadRoot :: forall k x a. (GCompare k, HasSpiderTimeline x) => k a -> Root x k -> Subscriber x a -> IO (SubscribeResult x a)
subscribeAndReadRoot k r sub = unlessDead (eventNodeHeightRef (rootNode r)) EventDead $ do
  entry <- DMap.lookup k <$> readIORef (rootSubscribed r)
  live <- case entry of
    Just RootKey {rootKeySubscribed = w} -> fmap (w,) <$> deRefWeak w
    Nothing -> pure Nothing
  (weakSubscribed, subscribed) <- case live of
    Just found -> {-# SCC "hitRoot" #-} pure found
    Nothing ->
      {-# SCC "missRoot" #-}
      do
        for_ entry $ runRootKeyTeardown (rootSubscribed r) k . rootKeyTeardown
        subscribers <- WeakBag.empty
        tracePropagate (Proxy :: Proxy x) "subscribeAndReadRoot: calling rootInit"
        RootInit initialize <- readIORef $ rootInit r
        teardown <- initialize k $ RootTrigger (rootOccurrence r) (rootSubscribed r) k
        nid <- newNodeId
        let !subscribed =
              RootSubscribed
                { rootSubscribedSubscribers = subscribers
                , rootSubscribedNodeId = nid
                }
        teardownVar <- newMVar $ Just teardown
        weakSubscribed <- mkWeakPtr subscribed $ Just $ runRootKeyTeardown (rootSubscribed r) k teardownVar
        void $ atomicModifyIORef'_ (rootSubscribed r) $ DMap.insert k $ RootKey weakSubscribed teardownVar
        pure (weakSubscribed, lazy subscribed)
  let fields = lazy subscribed -- 'lazy' used as in 'cachedSubscription'
      subscribers = rootSubscribedSubscribers fields
  ticket <- WeakBag.insert sub subscribers
  occ <- coerce . DMap.lookup k <$> readIORef (rootOccurrence r)
  let unsubscribeRoot = do
        WeakBag.remove ticket
        noSubscribers <- WeakBag.isEmpty subscribers
        when noSubscribers $ finalize weakSubscribed
        touch ticket
  return $ SubscribeResult (EventSubscription unsubscribeRoot (toAny subscribed) (rootNode r)) occ

runRootKeyTeardown :: GCompare k => IORef (DMap k (RootKey x)) -> k a -> MVar (Maybe (IO ())) -> IO ()
runRootKeyTeardown rootMap k teardownVar = Control.Exception.mask $ \restore -> do
  teardown <- takeMVar teardownVar
  restore (sequence_ teardown)
    `Control.Exception.finally` ( do
                                    putMVar teardownVar Nothing
                                    void
                                      $ atomicModifyIORef'_ rootMap
                                      $ DMap.update (\e -> if rootKeyTeardown e == teardownVar then Nothing else Just e) k
                                )

newtype EventSelectorInt x a = EventSelectorInt {selectInt :: Int -> Event x a}

{-# INLINE [0] mergeG #-}
mergeG
  :: forall k q x v
   . (HasSpiderTimeline x, GCompare k)
  => (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMap k q)
  -> Event x (DMap k v)
mergeG nt d = cacheEventImpl (mergeCheapImpl nt d)

{-# INLINE [0] mergeWithMove #-}
mergeWithMove
  :: forall k v q x
   . (HasSpiderTimeline x, GCompare k)
  => (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMapWithMove k q)
  -> Event x (DMap k v)
mergeWithMove nt d = cacheEventImpl (mergeCheapWithMoveImpl nt d)

{-# INLINE [0] mergeCheap #-}
mergeCheap
  :: forall k x q v
   . (HasSpiderTimeline x, GCompare k)
  => (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMap k q)
  -> Event x (DMap k v)
mergeCheap = mergeCheapImpl

{-# INLINE mergeCheapImpl #-}
mergeCheapImpl
  :: forall k x q v
   . (HasSpiderTimeline x, GCompare k)
  => (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMap k q)
  -> Event x (DMap k v)
mergeCheapImpl nt = genericMergeCheap unMergeSubscribedParent getInitialSubscribers updateMe
  where
    updateMe :: MergeUpdateFunc (DMap k) v x (PatchDMap k q) (MergeSubscribedParent x)
    updateMe subscriber heightBagRef oldParents (PatchDMap p) =
      updateMergeParents nt subscriber heightBagRef oldParents p

    getInitialSubscribers :: MergeInitFunc (DMap k) v (DMap k q) x (MergeSubscribedParent x)
    getInitialSubscribers = initMergeParents nt (\k -> pure (pure k, MergeSubscribedParent))

{-# INLINE [0] mergeCheapWithMove #-}
mergeCheapWithMove
  :: forall k x v q
   . (HasSpiderTimeline x, GCompare k)
  => (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMapWithMove k q)
  -> Event x (DMap k v)
mergeCheapWithMove = mergeCheapWithMoveImpl

{-# INLINE mergeCheapWithMoveImpl #-}
mergeCheapWithMoveImpl
  :: forall k x v q
   . (HasSpiderTimeline x, GCompare k)
  => (forall a. q a -> Event x (v a))
  -> DynamicS x (PatchDMapWithMove k q)
  -> Event x (DMap k v)
mergeCheapWithMoveImpl nt = genericMergeCheap _mergeSubscribedParentWithMove_subscription getInitialSubscribers updateMe
  where
    updateMe :: MergeUpdateFunc (DMap k) v x (PatchDMapWithMove k q) (MergeSubscribedParentWithMove x k)
    updateMe subscriber heightBagRef oldParents p = do
      let subscribeParent :: forall a. k a -> Event x (v a) -> EventM x (Maybe (MergeSubscribedParentWithMove x k a))
          subscribeParent k e = do
            keyRef <- liftIO $ newIORef k
            subscribeMergeParent heightBagRef e (subscriber $ liftIO $ readIORef keyRef) >>= \case
              SubscribeResult subscription _ -> pure $ Just $ MergeSubscribedParentWithMove subscription keyRef
              EventDead -> pure Nothing
          subscribeNode :: forall a. k a -> PatchDMapWithMove.NodeInfo k q a -> EventM x (PatchDMapWithMove.NodeInfo k (MergeSubscribedParentWithMove x k) a)
          subscribeNode k ni = do
            from <- case PatchDMapWithMove._nodeInfo_from ni of
              PatchDMapWithMove.From_Insert q ->
                maybe PatchDMapWithMove.From_Delete PatchDMapWithMove.From_Insert <$> subscribeParent k (nt q)
              PatchDMapWithMove.From_Delete -> pure PatchDMapWithMove.From_Delete
              PatchDMapWithMove.From_Move fromKey -> pure $ PatchDMapWithMove.From_Move fromKey
            pure $ PatchDMapWithMove.NodeInfo from $ PatchDMapWithMove._nodeInfo_to ni
      p' <-
        PatchDMapWithMove.unsafePatchDMapWithMove
          <$> DMap.traverseWithKey subscribeNode (PatchDMapWithMove.unPatchDMapWithMove p)
      -- Collect old parents for deletion and update the keys of moved parents
      let moveOrDelete :: forall a. k a -> PatchDMapWithMove.NodeInfo k q a -> MergeSubscribedParentWithMove x k a -> Constant (EventM x (Maybe (EventSubscription x))) a
          moveOrDelete _ ni parent = Constant $ case getComposeMaybe $ PatchDMapWithMove._nodeInfo_to ni of
            Nothing -> do
              let subscription = _mergeSubscribedParentWithMove_subscription parent
              liftIO $ forgetMergeParentHeight heightBagRef subscription
              return $ Just subscription
            Just toKey -> do
              liftIO $ writeIORef (_mergeSubscribedParentWithMove_key parent) $! toKey
              return Nothing
      toDelete <-
        fmap catMaybes
          $ mapM (\(_ :=> v) -> getConstant v)
          $ DMap.toList
          $ DMap.intersectionWithKey moveOrDelete (unPatchDMapWithMove p) oldParents

      return (toDelete, applyAlways p' oldParents)
    getInitialSubscribers :: MergeInitFunc (DMap k) v (DMap k q) x (MergeSubscribedParentWithMove x k)
    getInitialSubscribers = initMergeParents nt parentAt
      where
        -- A moved parent keeps its subscription, so its subscriber reads the
        -- key from a ref that the patch function updates.
        parentAt :: forall a. k a -> EventM x (EventM x (k a), EventSubscription x -> MergeSubscribedParentWithMove x k a)
        parentAt k = do
          keyRef <- liftIO $ newIORef k
          pure (liftIO $ readIORef keyRef, (`MergeSubscribedParentWithMove` keyRef))

type MergeUpdateFunc map v x p s =
  (forall a. EventM x (MapKey map a) -> Subscriber x (v a))
  -> IORef HeightBag
  -> map s
  -> p
  -> EventM x ([EventSubscription x], map s)

type MergeGetSubscription x s = forall a. s a -> EventSubscription x

type MergeInitFunc map v t x s =
  t
  -> (forall a. EventM x (MapKey map a) -> Subscriber x (v a))
  -> IORef HeightBag
  -> EventM x (map v, map s)

data MergeChangeSubscription x
  = MergeChangeNotSubscribed
  | MergeChangeSubscribed !(EventSubscription x)
  | -- | The parent set can only shrink.
    MergeChangeDead
  | MergeChangeUnsubscribed

{-# INLINE initMergeParents #-}
initMergeParents
  :: forall map q v x s
   . IsMap map
  => (forall a. q a -> Event x (v a))
  -> (forall a. MapKey map a -> EventM x (EventM x (MapKey map a), EventSubscription x -> s a))
  -> MergeInitFunc map v (map q) x s
initMergeParents nt parentAt initialParents subscriber heightBagRef = do
  occurrencesRef <- liftIO $ newIORef mapEmpty
  let subscribeParents :: [DSum (MapKey map) q] -> EventM x [DSum (MapKey map) s]
      subscribeParents [] = pure []
      subscribeParents ((k :=> e) : rest) = do
        (getKey, toParent) <- parentAt k
        subscribeMergeParent heightBagRef (nt e) (subscriber getKey) >>= \case
          SubscribeResult subscription parentOcc -> do
            liftIO $ for_ parentOcc $ modifyIORef' occurrencesRef . mapInsert k
            ((k :=> toParent subscription) :) <$> subscribeParents rest
          EventDead -> subscribeParents rest
  parents <- subscribeParents $ mapToList initialParents
  occurrences <- liftIO $ readIORef occurrencesRef
  pure (occurrences, mapFromDistinctAscList parents)

{-# INLINE updateMergeParents #-}
updateMergeParents
  :: forall map q v x
   . IsMap map
  => (forall a. q a -> Event x (v a))
  -> MergeUpdateFunc map v x (map (ComposeMaybe q)) (MergeSubscribedParent x)
updateMergeParents nt subscriber heightBagRef oldParents patch =
  foldM updateParent ([], oldParents) $ mapToList patch
  where
    updateParent (subscriptionsToKill, parents) (k :=> ComposeMaybe maybeEvent) = do
      -- A patch that inserts an event that has died has the same effect as a
      -- patch that deletes the key.
      (maybeOldSubscribed, newParents) <- case maybeEvent of
        Nothing -> pure $ mapDeleteLookup k parents
        Just e ->
          subscribeMergeParent heightBagRef (nt e) (subscriber $ pure k) >>= \case
            SubscribeResult subscription _ -> pure $ mapInsertLookup k (MergeSubscribedParent subscription) parents
            EventDead -> pure $ mapDeleteLookup k parents
      for_ maybeOldSubscribed $
        liftIO . forgetMergeParentHeight heightBagRef . unMergeSubscribedParent
      pure
        ( maybeToList (unMergeSubscribedParent <$> maybeOldSubscribed) <> subscriptionsToKill
        , newParents
        )

subscribeMergeParent :: IORef HeightBag -> Event x a -> Subscriber x a -> EventM x (SubscribeResult x a)
subscribeMergeParent heightBagRef e sub = do
  result <- subscribeAndRead e sub
  case result of
    SubscribeResult subscription _ ->
      liftIO $ modifyIORef' heightBagRef . heightBagAddParent =<< eventSubscriptionHeight subscription
    EventDead -> pure ()
  pure result

forgetMergeParentHeight :: IORef HeightBag -> EventSubscription x -> IO ()
forgetMergeParentHeight heightBagRef subscription =
  modifyIORef' heightBagRef . heightBagRemoveParent =<< eventSubscriptionHeight subscription

data MergeSubscribed x map v s = MergeSubscribed
  { mergeSubscribedNode :: EventNode x
  , mergeSubscribedHeight :: !(IORef Height)
  , mergeSubscribedSubscriber :: Subscriber x (map v)
  , mergeSubscribedParentOccurrences :: !(IORef (map v))
  , mergeSubscribedHeightBag :: !(IORef HeightBag)
  , mergeSubscribedParents :: !(IORef (map s))
  , mergeSubscribedChangeSubscription :: !(IORef (MergeChangeSubscription x))
  , mergeSubscribedPropagateAtHeight :: EventM x ()
  }

checkMergeNotUnsubscribed :: String -> MergeSubscribed x map v s -> IO ()
checkMergeNotUnsubscribed debugNote subscribed =
  when debugFrame $
    readIORef (mergeSubscribedChangeSubscription subscribed) >>= \case
      MergeChangeUnsubscribed -> error $ "merge: " <> debugNote
      _ -> pure ()

checkMergeParentCount :: FoldableMap map => MergeSubscribed x map v s -> IO ()
checkMergeParentCount subscribed = do
  parents <- readIORef $ mergeSubscribedParents subscribed
  heights <- readIORef $ mergeSubscribedHeightBag subscribed
  when (mapSize parents /= heightBagParentCount heights)
    $ error
    $ "merge: " <> show (mapSize parents) <> " parents, but the height bag has " <> show (heightBagParentCount heights)

invalidateMergeHeight :: MergeSubscribed x map v s -> IO ()
invalidateMergeHeight subscribed = do
  checkMergeNotUnsubscribed "the height of an unsubscribed merge changes" subscribed
  invalidateOwnHeight (mergeSubscribedHeight subscribed) (subscriberInvalidateHeight $ mergeSubscribedSubscriber subscribed)

invalidateMergeHeightOnParentChange :: MergeSubscribed x map v s -> IO ()
invalidateMergeHeightOnParentChange subscribed =
  readIORef (mergeSubscribedChangeSubscription subscribed) >>= \case
    -- runFrame runs the frame's unsubscriptions before this, so the merge may
    -- already be unsubscribed
    MergeChangeUnsubscribed -> pure ()
    _ -> do
      own <- readIORef $ mergeSubscribedHeight subscribed
      case own of
        ValidHeight -> do
          heights <- readIORef $ mergeSubscribedHeightBag subscribed
          case heightBagHeight heights of
            new@ValidHeight | compareHeight own new == EQ -> pure ()
            _ -> invalidateMergeHeight subscribed
        _ -> pure ()

{-# INLINE recalculateMergeHeight #-}
recalculateMergeHeight :: MergeSubscribed x map v s -> IO ()
recalculateMergeHeight subscribed =
  recalculateOwnHeight (mergeSubscribedHeight subscribed) (subscriberRecalculateHeight $ mergeSubscribedSubscriber subscribed) $ do
    checkMergeNotUnsubscribed "an unsubscribed merge recalculates its height" subscribed
    heightBagHeight <$> readIORef (mergeSubscribedHeightBag subscribed)

checkCycle :: HasSpiderTimeline x => MergeSubscribed x map v s -> EventM x ()
checkCycle subscribed = do
  height <- liftIO $ readIORef $ mergeSubscribedHeight subscribed
  case height of
    DeadHeight -> liftIO $ error "checkCycle: a node that has died is propagating"
    ValidHeight -> when debugEnabled $ do
      currentHeight <- getCurrentHeight
      when ((height `compareHeight` currentHeight) /= GT)
        $ error
        $ "checkCycle: merge height " <> show height <> " not above current height " <> show currentHeight
    InvalidHeight -> liftIO $ throwEventLoopException $ mergeSubscribedNode subscribed

-- | Call this after a parent or the change event of a merge died.
mergeParentsDied :: (HasSpiderTimeline x, FoldableMap map) => MergeSubscribed x map v s -> IO ()
mergeParentsDied subscribed = do
  parents <- readIORef $ mergeSubscribedParents subscribed
  readIORef (mergeSubscribedChangeSubscription subscribed) >>= \case
    MergeChangeDead
      | mapNull parents ->
          changeHeightToDead (mergeSubscribedNode subscribed) (subscriberParentDied $ mergeSubscribedSubscriber subscribed)
    _ -> parentsDied $ mergeSubscribedNode subscribed

{-# INLINE genericMergeCheap #-}
genericMergeCheap
  :: forall map v x p s
   . (HasSpiderTimeline x, IsMap map)
  => MergeGetSubscription x s -> MergeInitFunc map v (PatchTarget p) x s -> MergeUpdateFunc map v x p s -> DynamicS x p -> Event x (map v)
genericMergeCheap getParent getInitialSubscribers updateFunc d = Event $ \sub -> do
  initialParents <- readBehaviorUntracked $ dynamicCurrent d
  accumRef <- liftIO $ newIORef $ error "merge: accumRef not yet initialized"
  heightBagRef <- liftIO $ newIORef heightBagEmpty
  parentsRef :: IORef (map s) <- liftIO $ newIORef $ error "merge: parentsRef not yet initialized"
  changeSubdRef <- liftIO $ newIORef MergeChangeNotSubscribed
  node <- newEventNode (error "merge: heightRef not yet initialized") (MergeNode changeSubdRef parentsRef getParent sub) (whoCreatedIORef changeSubdRef)
  let -- Without 'lazy', GHC makes the closures below capture the individual
      -- fields instead of the whole record.
      subscribed =
        lazy
          MergeSubscribed
            { mergeSubscribedNode = node
            , mergeSubscribedHeight = eventNodeHeightRef node
            , mergeSubscribedSubscriber = sub
            , mergeSubscribedParentOccurrences = accumRef
            , mergeSubscribedHeightBag = heightBagRef
            , mergeSubscribedParents = parentsRef
            , mergeSubscribedChangeSubscription = changeSubdRef
            , mergeSubscribedPropagateAtHeight = propagateAtHeight
            }

      propagateAtHeight = do
        height <- liftIO $ readIORef $ mergeSubscribedHeight subscribed
        currentHeight <- getCurrentHeight
        case height `compareHeight` currentHeight of
          LT -> error "Somehow a merge's height has been decreased after it was scheduled"
          GT -> scheduleMerge height $ mergeSubscribedPropagateAtHeight subscribed -- The height has been increased by a coincidence event.
          EQ -> do
            vals <- liftIO $ readIORef $ mergeSubscribedParentOccurrences subscribed
            liftIO $ writeIORef (mergeSubscribedParentOccurrences subscribed) $! mapEmpty
            -- TODO: Assert that vals is not empty
            subscriberPropagate (mergeSubscribedSubscriber subscribed) vals

      {-# INLINE parentSubscriber #-}
      parentSubscriber :: forall a. EventM x (MapKey map a) -> Subscriber x (v a)
      parentSubscriber getKey =
        let fields = lazy subscribed
        in Subscriber
             { subscriberPropagate = \a -> do
                 checkCycle fields
                 oldM <- liftIO $ readIORef $ mergeSubscribedParentOccurrences fields
                 k <- getKey
                 when debugFrame
                   $ debugOccurrence "merge: one parent fired twice in one frame"
                   $ mapLookup k oldM
                 let newM = mapInsert k a oldM
                 tracePropagate (Proxy :: Proxy x) $ "  size oldM = " <> show (mapSize oldM) <> "; size newM = " <> show (mapSize newM)
                 liftIO $ writeIORef (mergeSubscribedParentOccurrences fields) $! newM
                 when (mapNull oldM) $ do
                   -- Only schedule the firing once
                   height <- liftIO $ readIORef $ mergeSubscribedHeight fields
                   scheduleMerge height $ mergeSubscribedPropagateAtHeight fields
             , subscriberParentHeightChanged = \change height -> case change of
                 ParentHeightInvalidated -> do
                   heights <- readIORef $ mergeSubscribedHeightBag fields
                   let heights' = heightBagInvalidateParent height heights
                   writeIORef (mergeSubscribedHeightBag fields) $! heights'
                   own <- readIORef $ mergeSubscribedHeight fields
                   case own of
                     ValidHeight ->
                       when
                         (compareHeight (heightBagSuccHeight heights') (heightBagSuccHeight heights) == LT)
                         (invalidateMergeHeight fields)
                     _ -> pure ()
                 ParentHeightRecalculated -> do
                   modifyIORef' (mergeSubscribedHeightBag fields) $ heightBagRecalculateParent height
                   own <- readIORef $ mergeSubscribedHeight fields
                   case own of
                     ValidHeight -> when (compareHeight own height /= GT) $ invalidateMergeHeight fields
                     _ -> pure ()
                   recalculateMergeHeight fields
                 ParentDied -> do
                   k <- runEventM getKey
                   modifyIORef' (mergeSubscribedParents fields) $ mapUpdate (const Nothing) k
                   modifyIORef' (mergeSubscribedHeightBag fields) $ heightBagRemoveParent height
                   when debugEnabled $ checkMergeParentCount fields
                   mergeParentsDied fields
             }

      -- TODO: Be able to run as much of this as possible promptly
      updateParents patch =
        liftIO (readIORef $ mergeSubscribedChangeSubscription subscribed) >>= \case
          MergeChangeUnsubscribed -> return []
          MergeChangeDead | debugFrame -> error "merge: an occurrence of a dead change event"
          _ -> do
            oldParents <- liftIO $ readIORef $ mergeSubscribedParents subscribed
            (subscriptionsToKill, newParents) <- updateFunc parentSubscriber (mergeSubscribedHeightBag subscribed) oldParents patch
            liftIO $ writeIORef (mergeSubscribedParents subscribed) $! newParents
            when debugEnabled $ liftIO $ checkMergeParentCount subscribed
            liftIO
              $ parentsRemoved (mergeSubscribedNode subscribed)
              $ map _eventSubscription_node subscriptionsToKill
            return subscriptionsToKill

      deferParentUpdate patch = defer $ SomeMergeUpdate (updateParents patch) subscribed

  (dm, initialParentState) <- getInitialSubscribers initialParents parentSubscriber heightBagRef
  myHeight <- liftIO $ heightBagHeight <$> readIORef heightBagRef
  currentHeight <- getCurrentHeight
  let (occ, accum) =
        if heightSlotPassed currentHeight myHeight -- The merge would have fired already in this frame
          then (if mapNull dm then Nothing else Just dm, mapEmpty)
          else (Nothing, dm)
  unless (mapNull accum) $ scheduleMerge myHeight propagateAtHeight
  liftIO $ writeIORef accumRef $! accum
  liftIO $ writeIORef (eventNodeHeightRef node) $! myHeight
  liftIO $ writeIORef parentsRef $! initialParentState
  when debugEnabled $ liftIO $ checkMergeParentCount subscribed
  defer $
    SomeMergeInit $
      liftIO (readIORef $ mergeSubscribedChangeSubscription subscribed) >>= \case
        MergeChangeNotSubscribed -> do
          let changeEventDied =
                readIORef (mergeSubscribedChangeSubscription subscribed) >>= \case
                  MergeChangeSubscribed _ -> do
                    writeIORef (mergeSubscribedChangeSubscription subscribed) MergeChangeDead
                    mergeParentsDied subscribed
                  MergeChangeDead -> pure ()
                  _ -> error "merge: the change event of an unsubscribed merge died"
              changeSubscriber = terminalSubscriber changeEventDied $ \patch ->
                {-# SCC "traverseMergeChange" #-}
                do
                  tracePropagate (Proxy :: Proxy x) "SubscriberMerge/Change"
                  deferParentUpdate patch
          subscribeAndRead (dynamicUpdated d) changeSubscriber >>= \case
            SubscribeResult changeSubscription change -> do
              for_ change deferParentUpdate
              liftIO $ writeIORef (mergeSubscribedChangeSubscription subscribed) $ MergeChangeSubscribed changeSubscription
            EventDead -> liftIO $ writeIORef (mergeSubscribedChangeSubscription subscribed) MergeChangeDead
          liftIO $ parentsReplaced (mergeSubscribedNode subscribed)
        _ -> pure ()
  let unsubscribeAll = do
        parents <- readIORef $ mergeSubscribedParents subscribed
        mapFor_ parents $ unsubscribe . getParent
        writeIORef (mergeSubscribedParents subscribed) mapEmpty
        readIORef (mergeSubscribedChangeSubscription subscribed) >>= \case
          MergeChangeSubscribed changeSubscription -> unsubscribe changeSubscription
          _ -> pure ()
        writeIORef (mergeSubscribedChangeSubscription subscribed) MergeChangeUnsubscribed
        parentsReplaced node
  pure $ SubscribeResult (EventSubscription unsubscribeAll (toAny subscribed) node) occ

{-# NOINLINE [0] mergeInt #-}
{-# SPECIALIZE mergeInt :: DynamicS Global (PatchIntMap (Event Global a)) -> Event Global (IntMap a) #-}
mergeInt :: forall x a. HasSpiderTimeline x => DynamicS x (PatchIntMap (Event x a)) -> Event x (IntMap a)
mergeInt d = cacheEventImpl (mergeIntCheapImpl d)

{-# NOINLINE [0] mergeIntCheap #-}
{-# SPECIALIZE mergeIntCheap :: DynamicS Global (PatchIntMap (Event Global a)) -> Event Global (IntMap a) #-}
mergeIntCheap :: forall x a. HasSpiderTimeline x => DynamicS x (PatchIntMap (Event x a)) -> Event x (IntMap a)
mergeIntCheap = mergeIntCheapImpl

{-# INLINE mergeIntCheapImpl #-}
mergeIntCheapImpl :: forall x a. HasSpiderTimeline x => DynamicS x (PatchIntMap (Event x a)) -> Event x (IntMap a)
mergeIntCheapImpl = coerceEvent . genericMergeCheap unMergeSubscribedParent getInitialSubscribers updateMe
  where
    coerceEvent :: Event x (IntMapOf a Identity) -> Event x (IntMap a)
    coerceEvent = coerce

    eventOfIdentity :: forall b. Event x b -> Event x (Identity b)
    eventOfIdentity = coerce

    updateMe :: MergeUpdateFunc (IntMapOf a) Identity x (PatchIntMap (Event x a)) (MergeSubscribedParent x)
    updateMe subscriber heightBagRef oldParents (PatchIntMap p) =
      updateMergeParents eventOfIdentity subscriber heightBagRef oldParents (IntMapOf (coerce p) :: IntMapOf a (ComposeMaybe (Event x)))

    -- Not re-using 'initMergeParents' here; inserting each parent into
    -- IntMaps directly allocates less than going through lists of 'DSum'
    -- entries with 'Const2' keys and 'mapFromDistinctAscList'.
    getInitialSubscribers :: MergeInitFunc (IntMapOf a) Identity (IntMap (Event x a)) x (MergeSubscribedParent x)
    getInitialSubscribers initialParents subscriber heightBagRef = do
      occurrencesRef <- liftIO $ newIORef IntMap.empty
      parentsRef <- liftIO $ newIORef IntMap.empty
      forM_ (IntMap.toList initialParents) $ \(k, e) -> do
        subscribeMergeParent heightBagRef (eventOfIdentity e) (subscriber $ pure $ Const2 k) >>= \case
          SubscribeResult subscription parentOcc -> liftIO $ do
            for_ parentOcc $ \occurrence -> modifyIORef' occurrencesRef $ IntMap.insert k occurrence
            modifyIORef' parentsRef $ IntMap.insert k $ MergeSubscribedParent subscription
          EventDead -> pure ()
      occurrences <- liftIO $ readIORef occurrencesRef
      parents <- liftIO $ readIORef parentsRef
      pure (IntMapOf occurrences, IntMapOf parents)

newtype EventSelector x k = EventSelector {select :: forall a. k a -> Event x a}
newtype EventSelectorG x k v = EventSelectorG {selectG :: forall a. k a -> Event x (v a)}

{-# NOINLINE [1] fanG #-}
fanG :: (HasSpiderTimeline x, GCompare k) => Event x (DMap k v) -> EventSelectorG x k v
fanG e = unsafePerformIO $ do
  self <- newFan
  pure $ EventSelectorG $ \k -> eventFan k e self

{-# NOINLINE [1] fanInt #-}
fanInt :: forall x a. HasSpiderTimeline x => Event x (IntMap a) -> EventSelectorInt x a
fanInt e = unsafePerformIO $ do
  self <- newFan
  pure $ EventSelectorInt $ \k -> coerce $ eventFan (Const2 k) (coerce e :: Event x (IntMapOf a Identity)) self

runHoldInits :: HasSpiderTimeline x => IORef [SomeHoldInit x] -> IORef [SomeDynInit x] -> IORef [SomeMergeInit x] -> EventM x ()
runHoldInits holdInitRef dynInitRef mergeInitRef = do
  holdInits <- liftIO $ readIORef holdInitRef
  dynInits <- liftIO $ readIORef dynInitRef
  mergeInits <- liftIO $ readIORef mergeInitRef
  unless (null holdInits && null dynInits && null mergeInits) $ do
    liftIO $ writeIORef holdInitRef []
    liftIO $ writeIORef dynInitRef []
    liftIO $ writeIORef mergeInitRef []
    mapM_ initHold holdInits
    mapM_ initDyn dynInits
    mapM_ unSomeMergeInit mergeInits
    runHoldInits holdInitRef dynInitRef mergeInitRef

initHold :: forall x. HasSpiderTimeline x => SomeHoldInit x -> EventM x ()
initHold (SomeHoldInit h) = do
  liftIO (readIORef $ holdState h) >>= \case
    HoldLive e invalidators Nothing -> do
      -- Need to evaluate this so that we don't retain the Hold itself
      valueRef <- liftIO $ evaluate $ holdValue h
      let applyPatch patch = do
            old <- {-# SCC "read" #-} liftIO $ readIORef valueRef
            for_ ({-# SCC "apply" #-} apply patch old) $ \new -> do
              withIncreasedDepth (Proxy :: Proxy x) $
                tracePropagate (Proxy :: Proxy x) ("initHold: assigning Hold" <> showNodeId h)
              defer $ {-# SCC "assignment" #-} SomeAssignment valueRef invalidators new
          becomeConstant = writeIORef (holdState h) HoldConstant
      subscribeResult <- subscribeAndRead e $ terminalSubscriber becomeConstant $ \a ->
        {-# SCC "traverseHold" #-}
        do
          when debugPropagate $ traceM (Proxy :: Proxy x) $ liftIO $ do
            InvalidatorList n _ _ <- readIORef invalidators
            return $ "SubscriberHold" <> showNodeId h <> ": " <> show n
          applyPatch a
      case subscribeResult of
        SubscribeResult subscription occ -> do
          for_ occ applyPatch
          liftIO $ writeIORef (holdState h) $ HoldLive e invalidators $ Just subscription
        EventDead -> liftIO becomeConstant
    _ -> pure ()

initDyn :: HasSpiderTimeline x => SomeDynInit x -> EventM x ()
initDyn (SomeDynInit d) = void $ getDynHold d

newEventEnv :: IO (EventEnv x)
newEventEnv = do
  toAssignRef <- newIORef [] -- This should only actually get used when events are firing
  holdInitRef <- newIORef []
  dynInitRef <- newIORef []
  mergeUpdateRef <- newIORef []
  mergeInitRef <- newIORef []
  heightRef <- newIORef zeroHeight
  toClearRef <- newIORef []
  toClearRootRef <- newIORef []
  coincidenceInfosRef <- newIORef []
  queuedRootRetirementsRef <- newIORef []
  onEndCallbacksRef <- newIORef []
  nodesToMarkDeadAtEndOfFrameRef <- newIORef []
  delayedRef <- newIORef heightQueueEmpty
  nowRef <- newIORef Nothing
  lastReachabilityTreeChildKeyRef <- newIORef $ ReachabilityTreeChildKey 0
  nodesToRelinkRef <- newIORef []
  unreachableVertexCacheRef <- newIORef noPreorderNumberIntervals
  highestRootEventSearchPreorderNumberRef <- newIORef unnumbered
  preorderNumberBeforeRunningRootEventSearchRef <- newIORef unnumbered
  lowLinkOfVertexBeingVisitedByRootEventSearchRef <- newIORef unnumbered
  pure
    $ EventEnv toAssignRef holdInitRef dynInitRef mergeUpdateRef mergeInitRef toClearRef toClearRootRef heightRef coincidenceInfosRef queuedRootRetirementsRef onEndCallbacksRef nodesToMarkDeadAtEndOfFrameRef delayedRef nowRef
    $ RootEventSearchState lastReachabilityTreeChildKeyRef nodesToRelinkRef unreachableVertexCacheRef highestRootEventSearchPreorderNumberRef preorderNumberBeforeRunningRootEventSearchRef lowLinkOfVertexBeingVisitedByRootEventSearchRef

clearEventEnv :: EventEnv x -> IO ()
clearEventEnv (EventEnv toAssignRef holdInitRef dynInitRef mergeUpdateRef mergeInitRef toClearRef toClearRootRef heightRef coincidenceInfosRef _queuedRootRetirementsRef _onEndCallbacksRef _nodesToMarkDeadAtEndOfFrameRef delayedRef _nowRef _rootEventSearch) = do
  writeIORef toAssignRef []
  writeIORef holdInitRef []
  writeIORef dynInitRef []
  writeIORef mergeUpdateRef []
  writeIORef mergeInitRef []
  writeIORef heightRef zeroHeight
  when debugFrame $ do
    toClear <- readIORef toClearRef
    toClearRoot <- readIORef toClearRootRef
    unless (null toClear && null toClearRoot) $
      error "clearEventEnv: a clear was scheduled after clearOccurrences"
  writeIORef toClearRef []
  writeIORef toClearRootRef []
  writeIORef coincidenceInfosRef []
  when debugFrame $ do
    delayed <- readIORef delayedRef
    case heightQueueNext delayed of
      Nothing -> pure ()
      Just _ -> error "clearEventEnv: unprocessed scheduled merge"
  writeIORef delayedRef heightQueueEmpty

-- | Run an event action outside of a frame
runFrame :: forall x a. HasSpiderTimeline x => EventM x a -> SpiderHost x a -- TODO: This function also needs to hold the mutex
runFrame a = SpiderHost $ do
  do
    queuedRootRetirements <- readIORef $ eventEnvQueuedRootRetirements env
    unless (null queuedRootRetirements) $ do
      sequence_ =<< atomicModifyIORef' (eventEnvQueuedRootRetirements env) ([],)
      checkNoInitPending env
      markUnreachableNodesDead $ eventEnvRootEventSearch env
  writeIORef (eventEnvNow env) Nothing
  let go = do
        result <- a
        runHoldInits (eventEnvHoldInits env) (eventEnvDynInits env) (eventEnvMergeInits env) -- This must happen before doing the assignments, in case subscribing a Hold causes existing Holds to be read by the newly-propagated events
        return result
  result <- runEventM go
  clearOccurrences
  toAssign <- readIORef $ eventEnvAssignments env
  toReconnectRef <- newIORef []
  coincidenceInfos <- readIORef $ eventEnvResetCoincidences env
  forM_ toAssign $ \(SomeAssignment vRef iRef v) ->
    {-# SCC "assignment" #-}
    do
      writeIORef vRef v
      traceInvalidate "Invalidating Hold"
      writeIORef iRef =<< evaluate =<< invalidate toReconnectRef =<< readIORef iRef
  mergeUpdates <- readIORef $ eventEnvMergeUpdates env
  writeIORef (eventEnvMergeUpdates env) []
  tracePropagate (Proxy :: Proxy x) "Updating merges"
  mergeSubscriptionsToKill <- runEventM $ do
    subscriptionsToKill <- concat <$> mapM (\(SomeMergeUpdate update _) -> update) mergeUpdates
    -- Subscribing to a new merge parent coming from a patch can cause new
    -- deferred inits being added, evaluate them:
    runHoldInits (eventEnvHoldInits env) (eventEnvDynInits env) (eventEnvMergeInits env)
    pure subscriptionsToKill
  tracePropagate (Proxy :: Proxy x) "Updating merges done"
  toReconnect <- readIORef toReconnectRef
  clearEventEnv env
  let reconnectSwitch unsubscribes (SomeSwitchSubscribed subscribed) =
        {-# SCC "switchSubscribed" #-}
        do
          let reconnect behavior readSetRef = do
                (currentParent, weakInvalidator) <- readSwitchBehavior subscribed behavior readSetRef (eventEnvHoldInits env)
                void $ subscribeSwitchToCurrentParent subscribed behavior readSetRef weakInvalidator currentParent subscribeReconnect
                checkNoInitPending env
                parentsReplaced (switchSubscribedNode subscribed)
          (behavior, readSetRef, unsubscribeOldCurrentParent) <-
            readIORef (switchSubscribedState subscribed) >>= \case
              SwitchLive behavior readSetRef _ oldSubscription -> pure (behavior, readSetRef, unsubscribe oldSubscription)
              SwitchWithDeadCurrentParent behavior readSetRef _ -> pure (behavior, readSetRef, pure ())
              _ -> throwIO $ ErrorCall "runFrame: a dead or unsubscribed switch was invalidated"
          (unsubscribeOldCurrentParent : unsubscribes) <$ reconnect behavior readSetRef
  oldCurrentParentUnsubscribes <- foldM reconnectSwitch [] toReconnect
  liftIO $ mapM_ unsubscribe mergeSubscriptionsToKill
  liftIO $ sequence_ oldCurrentParentUnsubscribes
  let unsubscribeInner raised [] = pure raised
      unsubscribeInner raised (SomeResetCoincidence innerSubscription raisedCoincidence : rest) = do
        unsubscribe innerSubscription
        case raisedCoincidence of
          Nothing -> unsubscribeInner raised rest
          Just subscribed -> unsubscribeInner (SomeRaisedCoincidence subscribed : raised) rest
  raisedCoincidences <- unsubscribeInner [] coincidenceInfos
  forM_ toReconnect $ \(SomeSwitchSubscribed subscribed) ->
    {-# SCC "switchSubscribed" #-}
    readIORef (switchSubscribedState subscribed) >>= \case
      SwitchParentUnsubscribed -> pure ()
      SwitchWithDeadCurrentParent {} -> pure ()
      -- No node dies between the reconnections and here.
      SwitchDead -> throwIO $ ErrorCall "runFrame: a reconnected switch has died"
      SwitchLive _ _ _ parent -> do
        parentHeight <- eventSubscriptionHeight parent
        myHeight <- readIORef $ switchSubscribedHeight subscribed
        case myHeight of
          InvalidHeight -> pure ()
          ValidHeight -> do
            let heightChanged = case parentHeight of
                  ValidHeight -> compareHeight parentHeight myHeight /= EQ
                  _ -> True
            when heightChanged $
              subscriberInvalidateHeight (switchSubscribedSubscriber subscribed) myHeight
          DeadHeight -> throwIO $ ErrorCall "runFrame: a switch whose current parent can occur has died"
  for_ mergeUpdates $ \(SomeMergeUpdate _ subscribed) -> invalidateMergeHeightOnParentChange subscribed
  -- Raised coincidences go back to the height of their outer parent.
  forM_ raisedCoincidences $ \(SomeRaisedCoincidence subscribed) ->
    readIORef (coincidenceSubscribedOuterParent subscribed) >>= \case
      Just _ -> invalidateCoincidenceHeight subscribed
      -- Unsubscribed in this frame: it keeps its height.
      Nothing -> pure ()
  -- 'recalculateOwnHeight' does nothing for a node that was not invalidated.
  forM_ raisedCoincidences $ \(SomeRaisedCoincidence subscribed) -> recalculateCoincidenceHeight subscribed
  for_ mergeUpdates $ \(SomeMergeUpdate _ subscribed) -> recalculateMergeHeight subscribed
  forM_ toReconnect $ \(SomeSwitchSubscribed subscribed) ->
    readIORef (switchSubscribedState subscribed) >>= \case
      SwitchLive _ _ _ parent ->
        subscriberRecalculateHeight (switchSubscribedSubscriber subscribed) =<< eventSubscriptionHeight parent
      _ -> pure ()
  do
    nodesToMarkDead <- readIORef $ eventEnvNodesToMarkDeadAtEndOfFrame env
    unless (null nodesToMarkDead) $ do
      writeIORef (eventEnvNodesToMarkDeadAtEndOfFrame env) []
      sequence_ nodesToMarkDead
  checkNoInitPending env
  markUnreachableNodesDead $ eventEnvRootEventSearch env
  do
    onEndCallbacks <- readIORef $ eventEnvOnEndCallbacks env
    unless (null onEndCallbacks) $ do
      writeIORef (eventEnvOnEndCallbacks env) []
      sequence_ onEndCallbacks
  when debugFrame $ do
    nodesToMarkDead <- readIORef $ eventEnvNodesToMarkDeadAtEndOfFrame env
    unless (null nodesToMarkDead) $
      error "runFrame: a node was queued to be marked dead after the end-of-frame queue ran"
    checkNoPendingReachabilityWork $ eventEnvRootEventSearch env
  return result
  where
    env = spiderEventEnv @x

    clearOccurrences :: IO ()
    clearOccurrences = do
      toClear <- readIORef $ eventEnvClears env
      forM_ toClear $ \(Some (Clear ref)) -> {-# SCC "clear" #-} writeIORef ref Nothing
      toClearRoot <- readIORef $ eventEnvRootClears env
      forM_ toClearRoot $ \(Some (RootClear ref)) -> {-# SCC "rootClear" #-} writeIORef ref $! DMap.empty
      -- Empty the clear lists, so that the DEBUG_FRAME check can verify that no
      -- clear was scheduled that would have been dropped silently.
      when debugFrame $ do
        writeIORef (eventEnvClears env) []
        writeIORef (eventEnvRootClears env) []

    subscribeReconnect :: forall b. Event x b -> Subscriber x b -> IO (SubscribeResult x b)
    subscribeReconnect e sub =
      {-# SCC "subscribeSwitch" #-}
      do
        result <-
          runEventM $
            subscribeAndRead e sub <* runHoldInits (eventEnvHoldInits env) (eventEnvDynInits env) (eventEnvMergeInits env)
        clearOccurrences
        when debugEnabled $ do
          case result of
            SubscribeResult _ (Just _) -> error "subscribeReconnect: the new parent has an occurrence, which should be impossible when no event is firing"
            _ -> pure ()
          toAssign <- readIORef $ eventEnvAssignments env
          coincidenceInfos <- readIORef $ eventEnvResetCoincidences env
          unless (null toAssign && null coincidenceInfos) $
            error "subscribeReconnect: the reconnect subscribe deferred a hold assignment or a coincidence reset, which should be impossible when no event is firing"
        clearEventEnv env
        return result

-- | A root event search can't follow the update event of a hold or the change
-- event of a merge before its init, so root event searches run only after
-- 'runHoldInits' has run every deferred init. DEBUG_FRAME checks this before
-- each root event search.
checkNoInitPending :: EventEnv x -> IO ()
checkNoInitPending env =
  when debugFrame $ do
    holdInits <- readIORef $ eventEnvHoldInits env
    dynInits <- readIORef $ eventEnvDynInits env
    mergeInits <- readIORef $ eventEnvMergeInits env
    unless (null holdInits && null dynInits && null mergeInits) $
      error "checkNoInitPending: a root event search started while an init was pending"

--------------------------------------------------------------------------------
-- Height algo
--------------------------------------------------------------------------------

-- | The first phase of a height change: notify downstream of the height you're
-- leaving. The heightRef reads invalidHeight before notifying and until
-- the recalculation phase.
{-# INLINE invalidateOwnHeight #-}
invalidateOwnHeight :: IORef Height -> (Height -> IO ()) -> IO ()
invalidateOwnHeight heightRef notify = do
  oldHeight <- readIORef heightRef
  case oldHeight of
    InvalidHeight -> pure ()
    DeadHeight -> when debugFrame $ error "invalidateOwnHeight: a node that has died changes its height"
    ValidHeight -> do
      writeIORef heightRef $! invalidHeight
      notify oldHeight

-- | The second phase of a height change: the heightRef reads the new height
-- during downstream notification of recalculation.
{-# INLINE recalculateOwnHeight #-}
recalculateOwnHeight :: IORef Height -> (Height -> IO ()) -> IO Height -> IO ()
recalculateOwnHeight heightRef notify calculate = do
  oldHeight <- readIORef heightRef
  case oldHeight of
    ValidHeight -> pure ()
    DeadHeight -> when debugFrame $ error "recalculateOwnHeight: a node that has died changes its height"
    InvalidHeight ->
      calculate >>= \case
        InvalidHeight -> pure ()
        newHeight@ValidHeight -> do
          traceInvalidateHeight $ "recalculateOwnHeight: height: " <> show newHeight
          writeIORef heightRef $! newHeight
          notify newHeight
        DeadHeight -> error "recalculateOwnHeight: the new height is DeadHeight"

{-# INLINE changeHeightToDead #-}
changeHeightToDead :: forall x. HasSpiderTimeline x => EventNode x -> (Height -> IO ()) -> IO ()
changeHeightToDead node notifyParentDied = do
  let heightRef = eventNodeHeightRef node
  heightBeforeDeath <- readIORef heightRef
  when debugFrame $ case heightBeforeDeath of
    ValidHeight -> pure ()
    _ -> error $ "changeHeightToDead: the height is not valid: " <> show heightBeforeDeath
  writeIORef heightRef DeadHeight
  notifyParentDied heightBeforeDeath
  leaveReachabilityForestAndQueueChildren (rootEventSearchState @x) node

invalidateCoincidenceHeight :: CoincidenceSubscribed x a -> IO ()
invalidateCoincidenceHeight subscribed =
  invalidateOwnHeight (coincidenceSubscribedHeight subscribed) (invalidateCoincidenceSubscribers subscribed)

{-# INLINE invalidateCoincidenceSubscribers #-}
invalidateCoincidenceSubscribers :: CoincidenceSubscribed x a -> Height -> IO ()
invalidateCoincidenceSubscribers = subscriberInvalidateHeight . coincidenceSubscribedSubscriber

{-# INLINE recalculateCoincidenceSubscribers #-}
recalculateCoincidenceSubscribers :: CoincidenceSubscribed x a -> Height -> IO ()
recalculateCoincidenceSubscribers = subscriberRecalculateHeight . coincidenceSubscribedSubscriber

recalculateCoincidenceHeight :: CoincidenceSubscribed x a -> IO ()
recalculateCoincidenceHeight subscribed =
  recalculateOwnHeight (coincidenceSubscribedHeight subscribed) (recalculateCoincidenceSubscribers subscribed) (calculateCoincidenceHeight subscribed)

calculateCoincidenceHeight :: CoincidenceSubscribed x a -> IO Height
calculateCoincidenceHeight subscribed = do
  outerHeight <-
    readIORef (coincidenceSubscribedOuterParent subscribed) >>= \case
      Just outerSubscription -> eventSubscriptionHeight outerSubscription
      Nothing -> error "coincidence: the height of a coincidence that has died or unsubscribed changes"
  innerHeight <- maybe (return zeroHeight) getEventNodeHeight =<< readIORef (coincidenceSubscribedInnerParent subscribed)
  pure $ coincidenceHeight outerHeight innerHeight

data SomeSwitchSubscribed x = forall a. SomeSwitchSubscribed {-# NOUNPACK #-} (SwitchSubscribed x a)

invalidate :: IORef [SomeSwitchSubscribed x] -> InvalidatorList x -> IO (InvalidatorList x)
invalidate toReconnectRef (InvalidatorList _ _ wis) = do
  forM_ wis $ \wi -> do
    mi <- deRefWeak wi
    case mi of
      Nothing -> do
        traceInvalidate "invalidate Dead"
        return () -- TODO: Should we clean this up here?
      Just i -> do
        finalize wi -- Once something's invalidated, it doesn't need to hang around; this will change when some things are strict
        case i of
          InvalidatorPull p -> do
            traceInvalidate $ "invalidate: Pull" <> showNodeId p
            mVal <- readIORef $ pullValue p
            forM_ mVal $ \val -> do
              writeIORef (pullValue p) Nothing
              writeIORef (pullSubscribedInvalidators val) =<< evaluate =<< invalidate toReconnectRef =<< readIORef (pullSubscribedInvalidators val)
          InvalidatorSwitch subscribed -> do
            traceInvalidate $ "invalidate: Switch" <> showNodeId subscribed
            modifyIORef' toReconnectRef (SomeSwitchSubscribed subscribed :)
  return emptyInvalidatorList -- Since we always finalize everything, always return an empty list --TODO: There are some things that will need to be re-subscribed every time; we should try to avoid finalizing them

--------------------------------------------------------------------------------
-- Reflex integration
--------------------------------------------------------------------------------

-- | Designates the default, global Spider timeline
data SpiderTimeline x

type role SpiderTimeline nominal

-- | The default, global Spider environment
type Spider = SpiderTimeline Global

instance HasSpiderTimeline x => Reflex.Class.MonadSample (SpiderTimeline x) (EventM x) where
  {-# SPECIALIZE instance Reflex.Class.MonadSample (SpiderTimeline Global) (EventM Global) #-}
  {-# INLINEABLE sample #-}
  sample (SpiderBehavior b) = readBehaviorUntracked b

instance HasSpiderTimeline x => Reflex.Class.MonadHold (SpiderTimeline x) (EventM x) where
  {-# SPECIALIZE instance Reflex.Class.MonadHold (SpiderTimeline Global) (EventM Global) #-}

  -- hold and headE are INLINE in all four MonadHold instances, for the reason
  -- in the Reflex instance.
  {-# INLINE hold #-}
  hold = holdSpiderEventM
  {-# INLINEABLE holdDyn #-}
  holdDyn = holdDynSpiderEventM
  {-# INLINEABLE holdIncremental #-}
  holdIncremental = holdIncrementalSpiderEventM
  {-# INLINEABLE buildDynamic #-}
  buildDynamic = buildDynamicSpiderEventM
  {-# INLINE headE #-}
  headE (SpiderEvent e) = SpiderEvent <$> Reflex.Spider.Internal.headE e
  {-# INLINEABLE now #-}
  now = nowSpiderEventM

instance Reflex.Class.MonadSample (SpiderTimeline x) (SpiderPullM x) where
  {-# INLINEABLE sample #-}
  sample = coerce . readBehaviorTracked . unSpiderBehavior

instance HasSpiderTimeline x => Reflex.Class.MonadSample (SpiderTimeline x) (SpiderPushM x) where
  {-# SPECIALIZE instance Reflex.Class.MonadSample (SpiderTimeline Global) (SpiderPushM Global) #-}
  {-# INLINEABLE sample #-}
  sample (SpiderBehavior b) = SpiderPushM $ readBehaviorUntracked b

instance HasSpiderTimeline x => Reflex.Class.MonadHold (SpiderTimeline x) (SpiderPushM x) where
  {-# SPECIALIZE instance Reflex.Class.MonadHold (SpiderTimeline Global) (SpiderPushM Global) #-}
  {-# INLINE hold #-}
  hold v0 (SpiderEvent e) = SpiderPushM $ SpiderBehavior <$> holdBehavior v0 e
  {-# INLINEABLE holdDyn #-}
  holdDyn v0 (SpiderEvent e) = SpiderPushM $ fmap (SpiderDynamic . dynamicHold) $ Reflex.Spider.Internal.hold v0 $ coerce e
  {-# INLINEABLE holdIncremental #-}
  holdIncremental v0 (SpiderEvent e) = SpiderPushM $ SpiderIncremental . dynamicHold <$> Reflex.Spider.Internal.hold v0 e
  {-# INLINEABLE buildDynamic #-}
  buildDynamic getV0 (SpiderEvent e) = SpiderPushM $ fmap (SpiderDynamic . dynamicDyn) $ Reflex.Spider.Internal.buildDynamic (coerce getV0) $ coerce e
  {-# INLINE headE #-}
  headE (SpiderEvent e) = SpiderPushM $ SpiderEvent <$> Reflex.Spider.Internal.headE e
  {-# INLINEABLE now #-}
  now = SpiderPushM nowSpiderEventM

instance HasSpiderTimeline x => Monad (Reflex.Class.Dynamic (SpiderTimeline x)) where
  {-# INLINE (>>=) #-}
  x >>= f = SpiderDynamic $ dynamicDyn $ newJoinDyn $ newMapDyn (unSpiderDynamic . f) $ unSpiderDynamic x
#if !MIN_VERSION_base(4,13,0)
  {-# INLINE fail #-}
  fail _ = error "Dynamic does not support 'fail'"
#endif

{-# INLINEABLE newJoinDyn #-}
newJoinDyn :: HasSpiderTimeline x => DynamicS x (Identity (DynamicS x (Identity a))) -> Reflex.Spider.Internal.Dyn x (Identity a)
newJoinDyn d =
  let readV0 = readBehaviorTracked . dynamicCurrent =<< readBehaviorTracked (dynamicCurrent d)
      eOuter = Reflex.Spider.Internal.push (fmap (Just . Identity) . readBehaviorUntracked . dynamicCurrent . runIdentity) $ dynamicUpdated d
      eInner = Reflex.Spider.Internal.switch $ dynamicUpdated <$> dynamicCurrent d
      eBoth = Reflex.Spider.Internal.coincidence $ SpiderEvent . dynamicUpdated . runIdentity <$> dynamicUpdated d
      v' = unSpiderEvent $ Reflex.Class.leftmost $ map SpiderEvent [eBoth, eOuter, eInner]
  in Reflex.Spider.Internal.unsafeBuildDynamic readV0 v'

instance HasSpiderTimeline x => Functor (Reflex.Class.Dynamic (SpiderTimeline x)) where
  fmap = mapDynamicSpider
  x <$ d = R.unsafeBuildDynamic (return x) $ x <$ R.updated d

mapDynamicSpider :: HasSpiderTimeline x => (a -> b) -> Reflex.Class.Dynamic (SpiderTimeline x) a -> Reflex.Class.Dynamic (SpiderTimeline x) b
mapDynamicSpider f = SpiderDynamic . newMapDyn f . unSpiderDynamic
{-# INLINE [1] mapDynamicSpider #-}

instance HasSpiderTimeline x => Applicative (Reflex.Class.Dynamic (SpiderTimeline x)) where
  pure = SpiderDynamic . dynamicConst
  liftA2 f a b = SpiderDynamic $ Reflex.Spider.Internal.zipDynWith f (unSpiderDynamic a) (unSpiderDynamic b)
  SpiderDynamic a <*> SpiderDynamic b = SpiderDynamic $ Reflex.Spider.Internal.zipDynWith ($) a b
  a *> b = R.unsafeBuildDynamic (R.sample $ R.current b) $ R.leftmost [R.updated b, R.tag (R.current b) $ R.updated a]
  (<*) = flip (*>) -- There are no effects, so order doesn't matter

{-# INLINE holdSpiderEventM #-}
holdSpiderEventM :: HasSpiderTimeline x => a -> Reflex.Class.Event (SpiderTimeline x) a -> EventM x (Reflex.Class.Behavior (SpiderTimeline x) a)
holdSpiderEventM v0 e = fmap SpiderBehavior $ holdBehavior v0 $ unSpiderEvent e

holdDynSpiderEventM :: HasSpiderTimeline x => a -> Reflex.Class.Event (SpiderTimeline x) a -> EventM x (Reflex.Class.Dynamic (SpiderTimeline x) a)
holdDynSpiderEventM v0 e = fmap (SpiderDynamic . dynamicHold) $ Reflex.Spider.Internal.hold v0 $ coerce $ unSpiderEvent e

holdIncrementalSpiderEventM :: (HasSpiderTimeline x, Patch p) => PatchTarget p -> Reflex.Class.Event (SpiderTimeline x) p -> EventM x (Reflex.Class.Incremental (SpiderTimeline x) p)
holdIncrementalSpiderEventM v0 e = fmap (SpiderIncremental . dynamicHold) $ Reflex.Spider.Internal.hold v0 $ unSpiderEvent e

buildDynamicSpiderEventM :: HasSpiderTimeline x => SpiderPushM x a -> Reflex.Class.Event (SpiderTimeline x) a -> EventM x (Reflex.Class.Dynamic (SpiderTimeline x) a)
buildDynamicSpiderEventM getV0 e = fmap (SpiderDynamic . dynamicDyn) $ Reflex.Spider.Internal.buildDynamic (coerce getV0) $ coerce $ unSpiderEvent e

instance HasSpiderTimeline x => Reflex.Class.MonadSample (SpiderTimeline x) (SpiderHostFrame x) where
  {-# SPECIALIZE instance Reflex.Class.MonadSample (SpiderTimeline Global) (SpiderHostFrame Global) #-}
  sample = SpiderHostFrame . readBehaviorUntracked . unSpiderBehavior -- TODO: This can cause problems with laziness, so we should get rid of it if we can

instance HasSpiderTimeline x => Reflex.Class.MonadHold (SpiderTimeline x) (SpiderHostFrame x) where
  {-# SPECIALIZE instance Reflex.Class.MonadHold (SpiderTimeline Global) (SpiderHostFrame Global) #-}
  {-# INLINE hold #-}
  hold v0 e = SpiderHostFrame $ fmap SpiderBehavior $ holdBehavior v0 $ unSpiderEvent e
  {-# INLINEABLE holdDyn #-}
  holdDyn v0 e = SpiderHostFrame $ fmap (SpiderDynamic . dynamicHold) $ Reflex.Spider.Internal.hold v0 $ coerce $ unSpiderEvent e
  {-# INLINEABLE holdIncremental #-}
  holdIncremental v0 e = SpiderHostFrame $ fmap (SpiderIncremental . dynamicHold) $ Reflex.Spider.Internal.hold v0 $ unSpiderEvent e
  {-# INLINEABLE buildDynamic #-}
  buildDynamic getV0 e = SpiderHostFrame $ fmap (SpiderDynamic . dynamicDyn) $ Reflex.Spider.Internal.buildDynamic (coerce getV0) $ coerce $ unSpiderEvent e
  {-# INLINE headE #-}
  headE (SpiderEvent e) = SpiderHostFrame $ SpiderEvent <$> Reflex.Spider.Internal.headE e
  {-# INLINEABLE now #-}
  now = SpiderHostFrame Reflex.Class.now

instance HasSpiderTimeline x => Reflex.Class.MonadSample (SpiderTimeline x) (Reflex.Spider.Internal.ReadPhase x) where
  {-# SPECIALIZE instance Reflex.Class.MonadSample (SpiderTimeline Global) (Reflex.Spider.Internal.ReadPhase Global) #-}
  {-# INLINEABLE sample #-}
  sample = Reflex.Spider.Internal.ReadPhase . Reflex.Class.sample

instance HasSpiderTimeline x => Reflex.Class.MonadHold (SpiderTimeline x) (Reflex.Spider.Internal.ReadPhase x) where
  {-# SPECIALIZE instance Reflex.Class.MonadHold (SpiderTimeline Global) (Reflex.Spider.Internal.ReadPhase Global) #-}
  {-# INLINE hold #-}
  hold v0 e = Reflex.Spider.Internal.ReadPhase $ Reflex.Class.hold v0 e
  {-# INLINEABLE holdDyn #-}
  holdDyn v0 e = Reflex.Spider.Internal.ReadPhase $ Reflex.Class.holdDyn v0 e
  {-# INLINEABLE holdIncremental #-}
  holdIncremental v0 e = Reflex.Spider.Internal.ReadPhase $ Reflex.Class.holdIncremental v0 e
  {-# INLINEABLE buildDynamic #-}
  buildDynamic getV0 e = Reflex.Spider.Internal.ReadPhase $ Reflex.Class.buildDynamic getV0 e
  {-# INLINE headE #-}
  headE e = Reflex.Spider.Internal.ReadPhase $ Reflex.Class.headE e
  {-# INLINEABLE now #-}
  now = Reflex.Spider.Internal.ReadPhase Reflex.Class.now

--------------------------------------------------------------------------------
-- Host integration
--------------------------------------------------------------------------------

-- | Nothing when the event has died.
{-# INLINE subscribeSpiderEvent #-}
subscribeSpiderEvent :: forall x a. HasSpiderTimeline x => IO () -> R.Event (SpiderTimeline x) a -> EventM x (Maybe (SpiderEventHandle x a))
subscribeSpiderEvent onEnd e = do
  val <- liftIO $ newIORef Nothing
  onEndCallbackRef <- liftIO $ newIORef $ Just onEnd
  subscriptionRef <- liftIO $ newIORef Nothing
  let recordOccurrence = setOccurrence "subscribeEvent" val
      queueOnEndCallback f = modifyIORef' (eventEnvOnEndCallbacks (spiderEventEnv @x)) (f :)
      onParentDeath = do
        writeIORef subscriptionRef Nothing
        atomicModifyIORef' onEndCallbackRef (Nothing,) >>= traverse_ queueOnEndCallback
  subscribeAndRead (unSpiderEvent e) (terminalSubscriber onParentDeath recordOccurrence) >>= \case
    EventDead -> pure Nothing
    SubscribeResult subscription occ -> do
      for_ occ recordOccurrence
      liftIO $ writeIORef subscriptionRef $ Just subscription
      pure
        $ Just
        $ SpiderEventHandle
          { spiderEventHandleSubscription = subscriptionRef
          , spiderEventHandleValue = val
          }

instance HasSpiderTimeline x => Reflex.Host.Class.MonadSubscribeEvent (SpiderTimeline x) (SpiderHostFrame x) where
  {-# INLINEABLE subscribeEventUntilEnd #-}
  subscribeEventUntilEnd onEnd e = SpiderHostFrame $ subscribeSpiderEvent onEnd e
  {-# INLINEABLE subscribeEvent #-}
  subscribeEvent e =
    SpiderHostFrame $
      subscribeSpiderEvent (pure ()) e >>= \case
        Just eventHandle -> pure eventHandle
        Nothing -> liftIO $ SpiderEventHandle <$> newIORef Nothing <*> newIORef Nothing

instance HasSpiderTimeline x => Reflex.Host.Class.ReflexHost (SpiderTimeline x) where
  {-# SPECIALIZE instance Reflex.Host.Class.ReflexHost (SpiderTimeline Global) #-}
  type EventTrigger (SpiderTimeline x) = RootTrigger x
  type EventHandle (SpiderTimeline x) = SpiderEventHandle x
  type HostFrame (SpiderTimeline x) = SpiderHostFrame x

instance HasSpiderTimeline x => Reflex.Host.Class.MonadReadEvent (SpiderTimeline x) (Reflex.Spider.Internal.ReadPhase x) where
  {-# NOINLINE readEvent #-}
  readEvent h = Reflex.Spider.Internal.ReadPhase $ liftIO $ do
    result <- readIORef $ spiderEventHandleValue h
    touch h
    return result

instance HasSpiderTimeline x => Reflex.Host.Class.MonadReflexCreateTrigger (SpiderTimeline x) (SpiderHost x) where
  newEventWithTrigger = Reflex.Host.Class.newLazyEventWithTrigger $ \_ -> pure (pure ())
  newLazyEventWithTrigger f = SpiderHost $ do
    (e, trigger, retire) <- newEventWithTriggerIO f
    return (SpiderEvent e, trigger, retire)
  newFanEventWithTrigger f = SpiderHost $ do
    (es, triggers, retire) <- newFanEventWithTriggerIO f
    return (Reflex.Class.EventSelector $ SpiderEvent . Reflex.Spider.Internal.select es, triggers, retire)

instance HasSpiderTimeline x => Reflex.Host.Class.MonadReflexCreateTrigger (SpiderTimeline x) (SpiderHostFrame x) where
  newEventWithTrigger = Reflex.Host.Class.newLazyEventWithTrigger $ \_ -> pure (pure ())
  newLazyEventWithTrigger f = SpiderHostFrame $ EventM $ liftIO $ do
    (e, trigger, retire) <- newEventWithTriggerIO f
    return (SpiderEvent e, trigger, retire)
  newFanEventWithTrigger f = SpiderHostFrame $ EventM $ liftIO $ do
    (es, triggers, retire) <- newFanEventWithTriggerIO f
    return (Reflex.Class.EventSelector $ SpiderEvent . Reflex.Spider.Internal.select es, triggers, retire)

instance HasSpiderTimeline x => Reflex.Host.Class.MonadReflexHost (SpiderTimeline x) (SpiderHost x) where
  {-# SPECIALIZE instance Reflex.Host.Class.MonadReflexHost (SpiderTimeline Global) (SpiderHost Global) #-}
  type ReadPhase (SpiderHost x) = Reflex.Spider.Internal.ReadPhase x
  hostFrameAndRead = runHostFrameFireAndRead . runSpiderHostFrame

runHostFrameFireAndRead :: forall x a. HasSpiderTimeline x => EventM x ([DSum (RootTrigger x) Identity], Reflex.Spider.Internal.ReadPhase x a) -> SpiderHost x a
runHostFrameFireAndRead build = do
  let t = spiderTimeline :: SpiderTimelineEnv x
  SpiderHost $ withMVar (_spiderTimeline_lock (unSTE t)) $ \_ -> unSpiderHost $ runFrame $ do
    (roots, Reflex.Spider.Internal.ReadPhase readPhase) <- build
    env <- asksEventEnv id
    runHoldInits (eventEnvHoldInits env) (eventEnvDynInits env) (eventEnvMergeInits env)
    propagateAndRead roots readPhase

unsafeNewSpiderTimelineEnv :: forall x. IO (SpiderTimelineEnv x)
unsafeNewSpiderTimelineEnv = do
  lock <- newMVar ()
  env <- newEventEnv
  depthRef <- newTraceDepthRef
  return
    $ STE
    $ SpiderTimelineEnv
      { _spiderTimeline_lock = lock
      , _spiderTimeline_eventEnv = env
      , _spiderTimeline_depth = depthRef
      }

-- | Create a new SpiderTimelineEnv
newSpiderTimeline :: IO (Some SpiderTimelineEnv)
newSpiderTimeline = withSpiderTimeline (pure . Some)

data LocalSpiderTimeline (x :: Type) s

instance
  Reifies s (SpiderTimelineEnv x)
  => HasSpiderTimeline (LocalSpiderTimeline x s)
  where
  spiderTimeline = localSpiderTimeline Proxy $ reflect (Proxy :: Proxy s)

localSpiderTimeline
  :: proxy s
  -> SpiderTimelineEnv x
  -> SpiderTimelineEnv (LocalSpiderTimeline x s)
localSpiderTimeline _ = coerce

-- | Pass a new timeline to the given function.
withSpiderTimeline :: (forall x. HasSpiderTimeline x => SpiderTimelineEnv x -> IO r) -> IO r
withSpiderTimeline k = do
  env <- unsafeNewSpiderTimelineEnv
  reify env $ \s -> k $ localSpiderTimeline s env

newtype SpiderPullM (x :: Type) a = SpiderPullM (BehaviorM x a) deriving (Applicative, Functor, Monad, MonadFix, MonadIO)

newtype SpiderPushM (x :: Type) a = SpiderPushM (EventM x a) deriving (Applicative, Functor, Monad, MonadFix, MonadIO)

instance HasSpiderTimeline x => R.Reflex (SpiderTimeline x) where
  {-# SPECIALIZE instance R.Reflex (SpiderTimeline Global) #-}

  -- The methods that build events are INLINE, because in the SPECIALIZE
  -- dictionary the cached primitives are already specialized and the rewrite
  -- rules don't match them.
  newtype Behavior (SpiderTimeline x) a = SpiderBehavior {unSpiderBehavior :: Behavior x a}
  newtype Event (SpiderTimeline x) a = SpiderEvent {unSpiderEvent :: Event x a}
  newtype Dynamic (SpiderTimeline x) a = SpiderDynamic {unSpiderDynamic :: DynamicS x (Identity a)} -- deriving (Functor, Applicative, Monad)
  newtype Incremental (SpiderTimeline x) p = SpiderIncremental {unSpiderIncremental :: DynamicS x p}
  type PullM (SpiderTimeline x) = SpiderPullM x
  type PushM (SpiderTimeline x) = SpiderPushM x
  {-# INLINEABLE never #-}
  never = SpiderEvent eventNever
  {-# INLINEABLE constant #-}
  constant = SpiderBehavior . behaviorConst
  {-# INLINE push #-}
  push f = SpiderEvent . push (coerce f) . unSpiderEvent
  {-# INLINE pushCheap #-}
  pushCheap f = SpiderEvent . pushCheap (coerce f) . unSpiderEvent
  {-# INLINEABLE pull #-}
  pull = SpiderBehavior . pull . coerce
  {-# INLINE fanG #-}
  fanG e = R.EventSelectorG $ SpiderEvent . selectG (fanG (unSpiderEvent e))
  {-# INLINE mergeG #-}
  mergeG
    :: forall k2 (k :: k2 -> Type) q (v :: k2 -> Type)
     . GCompare k
    => (forall a. q a -> R.Event (SpiderTimeline x) (v a))
    -> DMap k q
    -> R.Event (SpiderTimeline x) (DMap k v)
  mergeG nt = SpiderEvent . mergeG (unSpiderEvent #. nt) . dynamicConst
  {-# INLINE switch #-}
  switch = SpiderEvent . switch . (coerce :: Behavior x (R.Event (SpiderTimeline x) a) -> Behavior x (Event x a)) . unSpiderBehavior
  {-# INLINE coincidence #-}
  coincidence = SpiderEvent . coincidence . unSpiderEvent
  {-# INLINEABLE current #-}
  current = SpiderBehavior . dynamicCurrent . unSpiderDynamic
  {-# INLINE updated #-}
  updated = SpiderEvent #. dynamicUpdated .# fmap coerce . unSpiderDynamic
  {-# INLINEABLE unsafeBuildDynamic #-}
  unsafeBuildDynamic readV0 v' = SpiderDynamic $ dynamicDyn $ unsafeBuildDynamic (coerce readV0) $ coerce $ unSpiderEvent v'
  {-# INLINEABLE unsafeBuildIncremental #-}
  unsafeBuildIncremental readV0 dv = SpiderIncremental $ dynamicDyn $ unsafeBuildDynamic (coerce readV0) $ unSpiderEvent dv
  {-# INLINE mergeIncrementalG #-}
  mergeIncrementalG nt = SpiderEvent #. mergeG (coerce #. nt) .# unSpiderIncremental
  {-# INLINE mergeIncrementalWithMoveG #-}
  mergeIncrementalWithMoveG nt = SpiderEvent #. mergeWithMove (coerce #. nt) .# unSpiderIncremental
  {-# INLINEABLE currentIncremental #-}
  currentIncremental = SpiderBehavior . dynamicCurrent . unSpiderIncremental
  {-# INLINE updatedIncremental #-}
  updatedIncremental = SpiderEvent . dynamicUpdated . unSpiderIncremental
  {-# INLINEABLE incrementalToDynamic #-}
  incrementalToDynamic (SpiderIncremental i) = SpiderDynamic $ dynamicDyn $ unsafeBuildDynamic (readBehaviorUntracked $ dynamicCurrent i) $ flip push (dynamicUpdated i) $ \p -> do
    c <- readBehaviorUntracked $ dynamicCurrent i
    return $ Identity <$> apply p c -- TODO: Avoid the redundant 'apply'
  eventCoercion Coercion = Coercion
  behaviorCoercion Coercion = Coercion
  dynamicCoercion Coercion = Coercion
  incrementalCoercion Coercion Coercion = Coercion
  {-# INLINE mergeIntIncremental #-}
  mergeIntIncremental = SpiderEvent . mergeInt . coerce
  {-# INLINE fanInt #-}
  fanInt e = R.EventSelectorInt $ SpiderEvent . selectInt (fanInt (unSpiderEvent e))

data RootTrigger x a
  = forall k. GCompare k => RootTrigger !(IORef (DMap k Identity)) !(IORef (DMap k (RootKey x))) !(k a)

data SpiderEventHandle x a = SpiderEventHandle
  { spiderEventHandleSubscription :: IORef (Maybe (EventSubscription x))
  , spiderEventHandleValue :: IORef (Maybe a)
  }

instance MonadRef (EventM x) where
  type Ref (EventM x) = Ref IO
  {-# INLINEABLE newRef #-}
  {-# INLINEABLE readRef #-}
  {-# INLINEABLE writeRef #-}
  newRef = liftIO . newRef
  readRef = liftIO . readRef
  writeRef r a = liftIO $ writeRef r a

instance MonadAtomicRef (EventM x) where
  {-# INLINEABLE atomicModifyRef #-}
  atomicModifyRef r f = liftIO $ atomicModifyRef r f

-- | The monad for actions that manipulate a Spider timeline identified by @x@
newtype SpiderHost (x :: Type) a = SpiderHost {unSpiderHost :: IO a}
  deriving (Applicative, Functor, MonadAsyncException, MonadException, MonadFix, MonadIO)

instance Monad (SpiderHost x) where
  {-# INLINEABLE (>>=) #-}
  SpiderHost x >>= f = SpiderHost $ x >>= unSpiderHost . f
#if !MIN_VERSION_base(4,13,0)
  {-# INLINABLE fail #-}
  fail = MonadFail.fail
#endif

instance MonadFail (SpiderHost x) where
  {-# INLINEABLE fail #-}
  fail s = SpiderHost $ MonadFail.fail s

-- | Run an action affecting the global Spider timeline; this will be guarded by
-- a mutex for that timeline
runSpiderHost :: SpiderHost Global a -> IO a
runSpiderHost (SpiderHost a) = a

-- | Run an action affecting a given Spider timeline; this will be guarded by a
-- mutex for that timeline
runSpiderHostForTimeline :: SpiderHost x a -> SpiderTimelineEnv x -> IO a
runSpiderHostForTimeline (SpiderHost a) _ = a

newtype SpiderHostFrame (x :: Type) a = SpiderHostFrame {runSpiderHostFrame :: EventM x a}
  deriving (Applicative, Functor, MonadAsyncException, MonadCatch, MonadException, MonadFix, MonadIO, MonadMask, MonadThrow)

instance Monad (SpiderHostFrame x) where
  {-# INLINEABLE (>>=) #-}
  SpiderHostFrame x >>= f = SpiderHostFrame $ x >>= runSpiderHostFrame . f
#if !MIN_VERSION_base(4,13,0)
  {-# INLINABLE fail #-}
  fail s = SpiderHostFrame $ fail s
#endif

-- | A root event with one key, its trigger, and the action that retires it.
newEventWithTriggerIO :: forall x a. HasSpiderTimeline x => (RootTrigger x a -> IO (IO ())) -> IO (Event x a, RootTrigger x a, IO ())
newEventWithTriggerIO f = do
  (es, triggers, retire) <- newFanEventWithTriggerIO $ \Refl -> f
  return (select es Refl, Reflex.Host.Class.selectTrigger triggers Refl, retire)

newFanEventWithTriggerIO
  :: forall x k
   . (HasSpiderTimeline x, GCompare k)
  => (forall a. k a -> RootTrigger x a -> IO (IO ()))
  -> IO (EventSelector x k, Reflex.Host.Class.TriggerSelector (SpiderTimeline x) k, IO ())
newFanEventWithTriggerIO f = do
  occRef <- newIORef DMap.empty
  subscribedRef <- newIORef DMap.empty
  initRef <- newIORef $ RootInit f
  node <-
    newEventNode zeroHeight RootNode (return ["root"])
  let retire = do
        -- The host can call the retire action more than once.
        let retireRoot = unlessDead (eventNodeHeightRef node) () $ do
              rootKeys <- readIORef subscribedRef
              subscribedKeys <-
                DMap.foldrWithKey
                  ( \_ rootKey rest ->
                      deRefWeak (rootKeySubscribed rootKey) >>= \case
                        Just subscribed -> (Some subscribed :) <$> rest
                        Nothing -> rest
                  )
                  (pure [])
                  rootKeys
              changeHeightToDead node $ \heightBeforeDeath ->
                forM_ subscribedKeys $ \(Some subscribed) ->
                  subscriberParentDied (bagSubscriber $ rootSubscribedSubscribers subscribed) heightBeforeDeath
              DMap.foldrWithKey (\k rootKey rest -> runRootKeyTeardown subscribedRef k (rootKeyTeardown rootKey) >> rest) (pure ()) rootKeys
              writeIORef initRef retiredRootInit
        atomicModifyIORef' (eventEnvQueuedRootRetirements (spiderEventEnv @x)) $ (,()) . (retireRoot :)
  let !r =
        Root
          { rootOccurrence = occRef
          , rootSubscribed = subscribedRef
          , rootInit = initRef
          , rootNode = node
          }
  return (EventSelector $ \k -> eventRoot k r, Reflex.Host.Class.TriggerSelector $ RootTrigger occRef subscribedRef, retire)

newtype ReadPhase x a = ReadPhase (EventM x a) deriving (Applicative, Functor, Monad, MonadFix)

instance MonadRef (SpiderHost x) where
  type Ref (SpiderHost x) = Ref IO
  newRef = SpiderHost . newRef
  readRef = SpiderHost . readRef
  writeRef r = SpiderHost . writeRef r

instance MonadAtomicRef (SpiderHost x) where
  atomicModifyRef r = SpiderHost . atomicModifyRef r

instance MonadRef (SpiderHostFrame x) where
  type Ref (SpiderHostFrame x) = Ref IO
  newRef = SpiderHostFrame . newRef
  readRef = SpiderHostFrame . readRef
  writeRef r = SpiderHostFrame . writeRef r

instance MonadAtomicRef (SpiderHostFrame x) where
  atomicModifyRef r = SpiderHostFrame . atomicModifyRef r

instance PrimMonad (SpiderHostFrame x) where
  type PrimState (SpiderHostFrame x) = PrimState IO
  primitive = SpiderHostFrame . EventM . primitive

-- | Read a behavior, and return whether the behavior is known to be constant
-- after and including this moment.
sampleIsConstant :: forall x a. HasSpiderTimeline x => Behavior x a -> EventM x (a, Bool)
sampleIsConstant b = do
  valueRef <- liftIO $ newIORef Nothing
  nid <- liftIO newNodeId
  let trackingPull = Pull {pullValue = valueRef, pullCompute = readBehaviorTracked b, pullNodeId = nid}
  a <- readBehaviorUntracked (behaviorPull trackingPull)
  constant <-
    liftIO (readIORef valueRef) >>= \case
      Just subscribed ->
        liftIO $ do
          checkNoInitPending $ spiderEventEnv @x
          let env = rootEventSearchState @x
          readSetRef <- newIORef $ pullSubscribedParents subscribed
          isNothing <$> withUnreachableVertexCache env (searchForRootEvent env (`searchReadSet` readSetRef))
      Nothing -> pure False
  pure (a, constant)

--------------------------------------------------------------------------------
-- Find out which events reach a live root event
--------------------------------------------------------------------------------
-- I.e. which events can still occur?
--
-- A root event occurs on its own. Any other event node occurs only when one of
-- its current parents occurs, and its parent-change parents can give it new
-- current parents (see Note [Parent-change parents]).
--
-- A node normally dies when all its current parents have died
-- ('changeHeightToDead'), which is a fact propagated from parent to child
-- starting from some known death.
--
-- Unfortunately, that doesn't work in the presence of cycles. Cycles occur with
-- event kinds that can have more than one parent (switches and merges). So each
-- switch or merge that has no current parents left but may still get new ones
-- is a "candidate" for root search ('needsRootEventSearch'), and
-- 'markUnreachableNodesDead' marks a candidate dead once no root event reaches
-- it.
--
-- To find out whether a root event reaches a node, a root event search does a
-- depth-first search through the parents of the node. It keeps the path that
-- it found in the "reachability forest", which is maintained in the nodes.
--
-- Event nodes form a graph, but we keep track of a *tree* of arbitrary paths to
-- roots, rather than the whole graph. Thus a node is only a member of a single
-- "reachability tree", and there can be multiple disjoint trees forming the
-- "reachability forest".

-- A node's reachability tree parent is the parent that a root event reaches it
-- through. A tree's reachability tree root is normally a root event. We only
-- search again for a root from a certain node when its reachability tree parent
-- dies or stops being its parent (e.g. due to switching). A node searching for
-- a root stops at a node whose reachability tree root is a root event, and the
-- searching node has its reachability path connected to the first node found
-- that is known to reach a root event.

-- | Whether a node is in the reachability forest. The node's preorder number
-- stays when the membership changes, because a node on the search stack needs
-- it. A root event doesn't get a number, since 'searchForRootEvent' returns at
-- a root event.
data ReachabilityForestMembership x
  = NotInReachabilityForest {-# UNPACK #-} !PreorderNumber
  | RootEventNotInReachabilityForest
  | InReachabilityForest {-# UNPACK #-} !(ReachabilityForestEntry x)

membershipPreorderNumber :: ReachabilityForestMembership x -> PreorderNumber
membershipPreorderNumber = \case
  NotInReachabilityForest number -> number
  RootEventNotInReachabilityForest -> unnumbered
  InReachabilityForest entry -> entryPreorderNumber entry

setMembershipPreorderNumber :: PreorderNumber -> ReachabilityForestMembership x -> ReachabilityForestMembership x
setMembershipPreorderNumber number = \case
  NotInReachabilityForest _ -> NotInReachabilityForest number
  RootEventNotInReachabilityForest -> error "setMembershipPreorderNumber: a root event has no preorder number"
  InReachabilityForest entry -> InReachabilityForest entry {entryPreorderNumber = number}

-- | The node's reachability tree parent, and its reachability tree children,
-- which need a relink when the node stops leading to a root event
-- ('leaveReachabilityForestAndQueueChildren').
data ReachabilityForestEntry x = ReachabilityForestEntry
  { entryPreorderNumber :: {-# UNPACK #-} !PreorderNumber
  , entryReachabilityTreeParent :: !(ReachabilityTreeParent x)
  , entryReachabilityTreeChildren :: !(IORef (ReachabilityTreeChildren x))
  , entryNodeWeak :: !(Weak (EventNode x))
  -- ^ The weak pointer in this node's entry among its reachability tree
  -- parent's children, kept so that a relink doesn't make a new one.
  , entryLinkCutNode :: !(LinkCutNode (IORef (ReachabilityForestMembership x)))
  -- ^ The node's place in a link-cut tree of the reachability forest, so that
  -- 'reachabilityTreeRootIsRootEvent' finds the reachability tree root in
  -- amortized O(log n) time instead of walking the reachability tree path. Its
  -- value is the node's membership.
  }

-- | A node's children in the reachability forest. A child deletes its entry
-- when it leaves its reachability tree parent ('leaveReachabilityTreeParent').
-- A collected child can't, so 'addReachabilityTreeChild' prunes the entries of
-- collected nodes once the map has had as many inserts as it had entries after
-- the last prune. As with a dynamic array's doubling, an insert costs
-- amortized O(1).
data ReachabilityTreeChildren x = ReachabilityTreeChildren
  { childEntries :: !(IntMap (ReachabilityTreeChild x))
  -- ^ Keyed by 'ReachabilityTreeChildKey'.
  , childInsertsSincePrune :: {-# UNPACK #-} !Int
  , childCountAfterPrune :: {-# UNPACK #-} !Int
  }

-- | The key of a node's entry among its reachability tree parent's children.
-- All keys come from 'rootEventSearchLastReachabilityTreeChildKey', so they are
-- unique across parents.
newtype ReachabilityTreeChildKey = ReachabilityTreeChildKey Int
  deriving (Enum)

-- | The weak pointer lets 'leaveReachabilityForestAndQueueChildren' queue the
-- child without its reachability tree parent keeping it alive. The membership
-- lets a prune cut a collected child from the reachability forest.
data ReachabilityTreeChild x = ReachabilityTreeChild !(Weak (EventNode x)) !(IORef (ReachabilityForestMembership x))

data ReachabilityTreeParent x
  = -- | The node is a root event, and the reachability tree root of its tree.
    NodeIsRootEvent
  | -- | The key of the node's entry among its reachability tree parent's
    -- children, and the reachability tree parent's membership.
    ReachabilityTreeParent {-# UNPACK #-} !ReachabilityTreeChildKey !(IORef (ReachabilityForestMembership x))
  | -- | The node dropped its reachability tree parent and is in
    -- 'rootEventSearchNodesToRelink', until 'markUnreachableNodesDead' finds a new
    -- reachability tree parent or takes the node out of the reachability
    -- forest. Until then it is the reachability tree root of its tree.
    ReachabilityTreeParentLost

-- | A weak pointer to the node for its entry among its reachability tree
-- parent's children ('ReachabilityTreeChild'). It is keyed on the height ref's
-- 'MutVar#' rather than its box, because the box doesn't exist once the ref is
-- unpacked into the node.
eventNodeWeakPointer :: EventNode x -> IO (Weak (EventNode x))
eventNodeWeakPointer node@EventNode {eventNodeHeightRef = IORef (STRef key)} = IO $ \state -> case mkWeakNoFinalizer# key node state of
  (# state', weak #) -> (# state', Weak weak #)

newReachabilityTreeChildKey :: RootEventSearchState x -> IO ReachabilityTreeChildKey
newReachabilityTreeChildKey env = do
  key <- succ <$> readIORef (rootEventSearchLastReachabilityTreeChildKey env)
  writeIORef (rootEventSearchLastReachabilityTreeChildKey env) key
  pure key

-- | The path from one of the start nodes to a root event or to a node whose
-- reachability tree root is a root event, start node first, or Nothing when no
-- root event reaches them, as for a cycle that no root event reaches. The
-- search goes through nodes in the reachability forest whose reachability tree
-- root isn't a root event, so a relink never stops on a path through itself.
{-# INLINE searchForRootEvent #-}
searchForRootEvent :: HasSpiderTimeline x => RootEventSearchState x -> ((EventNode x -> IO Bool) -> IO Bool) -> IO (Maybe (NonEmpty (EventNode x)))
searchForRootEvent env searchStart = do
  startSearch env
  -- Failed visits never write @pathRef@: the visit that finds the end of the
  -- path writes it, and the visits on the path add their node as the recursion
  -- returns.
  pathRef <- newIORef Nothing
  let visit node = do
        membership <- readIORef $ eventNodeMembership node
        wasVisited <- checkVisitedAndLowerLowLink env $ membershipPreorderNumber membership
        if wasVisited
          then pure False
          else unlessDead (eventNodeHeightRef node) False $ do
            endsAtRootEvent <- case membership of
              InReachabilityForest entry -> reachabilityTreeRootIsRootEvent entry
              RootEventNotInReachabilityForest -> pure True
              NotInReachabilityForest _ -> pure False
            if endsAtRootEvent
              then True <$ writeIORef pathRef (Just (node :| []))
              else numberVertexAndSearchParents env $ \number -> do
                modifyIORef' (eventNodeMembership node) $ setMembershipPreorderNumber number
                foundRootEvent <- anyParent node visit
                when foundRootEvent $ modifyIORef' pathRef $ fmap $ NonEmpty.cons node
                pure foundRootEvent
  searchStart visit *> readIORef pathRef

startSearch :: RootEventSearchState x -> IO ()
startSearch env = do
  writeIORef (rootEventSearchPreorderNumberBeforeRunningSearch env) =<< readIORef (rootEventSearchHighestPreorderNumber env)
  writeIORef (rootEventSearchLowLinkOfVertexBeingVisited env) maxBound

-- | The number that a root event search gives a vertex (an event node or a read
-- set) when it visits it, so that it only goes through each vertex once. The
-- numbers keep increasing across searches, so a number after
-- 'rootEventSearchPreorderNumberBeforeRunningSearch' means that the running
-- search visited the vertex.
newtype PreorderNumber = PreorderNumber Int
  deriving (Bounded, Enum, Eq, Ord)

-- | The number of an unvisited vertex.
unnumbered :: PreorderNumber
unnumbered = PreorderNumber 0

-- | Whether the running search visited the vertex, or an earlier one put it in
-- the unreachable vertex cache. A vertex that the running search visited is on
-- Tarjan's stack ('numberVertexAndSearchParents'), so the low link takes its
-- number.
{-# INLINE checkVisitedAndLowerLowLink #-}
checkVisitedAndLowerLowLink :: RootEventSearchState x -> PreorderNumber -> IO Bool
checkVisitedAndLowerLowLink env number = do
  unreachableVertexCache <- readIORef $ rootEventSearchUnreachableVertexCache env
  if inPreorderNumberIntervals number unreachableVertexCache
    then pure True
    else do
      preorderNumberBeforeRunningSearch <- readIORef (rootEventSearchPreorderNumberBeforeRunningSearch env)
      if number > preorderNumberBeforeRunningSearch
        then do
          lowLink <- readIORef (rootEventSearchLowLinkOfVertexBeingVisited env)
          when (number < lowLink) $ writeIORef (rootEventSearchLowLinkOfVertexBeingVisited env) number
          pure True
        else pure False

-- | Disjoint intervals of preorder numbers. The keys/values are the first/last
-- numbers of the intervals.
newtype PreorderNumberIntervals = PreorderNumberIntervals (IntMap Int)

noPreorderNumberIntervals :: PreorderNumberIntervals
noPreorderNumberIntervals = PreorderNumberIntervals IntMap.empty

nullPreorderNumberIntervals :: PreorderNumberIntervals -> Bool
nullPreorderNumberIntervals (PreorderNumberIntervals intervals) = IntMap.null intervals

-- | Adds the interval from @first@ to @lastNumber@, which must contain every
-- interval that starts after @first@.
addPreorderNumberInterval :: PreorderNumber -> PreorderNumber -> PreorderNumberIntervals -> PreorderNumberIntervals
addPreorderNumberInterval (PreorderNumber first) (PreorderNumber lastNumber) (PreorderNumberIntervals intervals) =
  PreorderNumberIntervals $ IntMap.insert first lastNumber $ fst $ IntMap.split first intervals

inPreorderNumberIntervals :: PreorderNumber -> PreorderNumberIntervals -> Bool
inPreorderNumberIntervals (PreorderNumber number) (PreorderNumberIntervals intervals) =
  not (IntMap.null intervals) && case IntMap.lookupLE number intervals of
    Just (_, lastNumberOfInterval) -> number <= lastNumberOfInterval
    Nothing -> False

-- | The visit step of Tarjan's strongly connected components algorithm, with
-- the preorder number as the index. When @storeNumberAndSearchParents@ finds
-- no root event and the vertex is the root of its component, the vertex and
-- every vertex visited after it go into the unreachable vertex cache. A vertex
-- with an older low link stays out, since it may only have failed because a
-- vertex on the stack isn't finished yet.
numberVertexAndSearchParents :: RootEventSearchState x -> (PreorderNumber -> IO Bool) -> IO Bool
numberVertexAndSearchParents env storeNumberAndSearchParents = do
  number <- succ <$> readIORef (rootEventSearchHighestPreorderNumber env)
  writeIORef (rootEventSearchHighestPreorderNumber env) number
  enclosingLowLink <- readIORef (rootEventSearchLowLinkOfVertexBeingVisited env)
  writeIORef (rootEventSearchLowLinkOfVertexBeingVisited env) number
  foundRootEvent <- storeNumberAndSearchParents number
  -- Once a root event is found, the low links no longer matter.
  unless foundRootEvent $ do
    lowLink <- readIORef (rootEventSearchLowLinkOfVertexBeingVisited env)
    when (lowLink == number) $ do
      lastNumber <- readIORef (rootEventSearchHighestPreorderNumber env)
      modifyIORef' (rootEventSearchUnreachableVertexCache env) $ addPreorderNumberInterval number lastNumber
    writeIORef (rootEventSearchLowLinkOfVertexBeingVisited env) $ min enclosingLowLink lowLink
  pure foundRootEvent

-- | Whether the reachability tree root of a node is a root event. It isn't
-- when the node, or a node on its reachability tree path, waits for a relink.
reachabilityTreeRootIsRootEvent :: ReachabilityForestEntry x -> IO Bool
reachabilityTreeRootIsRootEvent entry = case entryReachabilityTreeParent entry of
  NodeIsRootEvent -> pure True
  ReachabilityTreeParentLost -> pure False
  ReachabilityTreeParent _ _ -> do
    reachabilityTreeRoot <- findRoot $ entryLinkCutNode entry
    readIORef (linkCutValue reachabilityTreeRoot) >>= \case
      InReachabilityForest reachabilityTreeRootEntry
        | NodeIsRootEvent <- entryReachabilityTreeParent reachabilityTreeRootEntry -> pure True
      _ -> pure False

-- | Runs an action whose root event searches cache the vertices they find
-- unreachable ('numberVertexAndSearchParents'), so later searches in the
-- action skip them. The cache stays valid because nothing adds parents to a
-- node during the action. Calls don't nest.
{-# INLINE withUnreachableVertexCache #-}
withUnreachableVertexCache :: RootEventSearchState x -> IO a -> IO a
withUnreachableVertexCache env action =
  action <* writeIORef (rootEventSearchUnreachableVertexCache env) noPreorderNumberIntervals

-- | Adds the path of a root event search to the reachability forest, each node
-- as the reachability tree child of the next. The search went through every
-- node but the last, so none of them is on the reachability tree path of a
-- later node, and linking them from the end makes no cycle.
-- @childFromPreviousNode@ is the entry of the node before the first node of the
-- list, and its key.
addPathToReachabilityForest :: RootEventSearchState x -> Maybe (ReachabilityTreeChildKey, ReachabilityTreeChild x) -> NonEmpty (EventNode x) -> IO ()
addPathToReachabilityForest env childFromPreviousNode (node :| rest) = do
  let membershipRef = eventNodeMembership node
      register entry = do
        writeIORef membershipRef $! InReachabilityForest entry
        for_ childFromPreviousNode $ uncurry $ addReachabilityTreeChild entry
  membership <- readIORef membershipRef
  case rest of
    -- The root event search stopped here: at a node whose reachability tree
    -- root is a root event, or at a root event.
    [] -> case membership of
      InReachabilityForest entry -> register entry
      RootEventNotInReachabilityForest -> register =<< newReachabilityForestEntry node unnumbered NodeIsRootEvent
      NotInReachabilityForest _ -> error "addPathToReachabilityForest: the path ends at a node that is not a root event and not in the reachability forest"
    nextNode : nodesAfterNextNode -> do
      key <- newReachabilityTreeChildKey env
      let reachabilityTreeParentMembershipRef = eventNodeMembership nextNode
          reachabilityTreeParent = ReachabilityTreeParent key reachabilityTreeParentMembershipRef
      entry <- case membership of
        NotInReachabilityForest number -> newReachabilityForestEntry node number reachabilityTreeParent
        -- A relink starts at this node, or goes through it.
        InReachabilityForest entry -> do
          leaveReachabilityTreeParent entry
          pure entry {entryReachabilityTreeParent = reachabilityTreeParent}
        RootEventNotInReachabilityForest -> error "addPathToReachabilityForest: the path goes through a root event"
      addPathToReachabilityForest env (Just (key, ReachabilityTreeChild (entryNodeWeak entry) membershipRef)) (nextNode :| nodesAfterNextNode)
      readIORef reachabilityTreeParentMembershipRef >>= \case
        InReachabilityForest reachabilityTreeParentEntry -> link (entryLinkCutNode entry) (entryLinkCutNode reachabilityTreeParentEntry)
        _ -> error "addPathToReachabilityForest: the reachability tree parent is not in the reachability forest"
      register entry

newReachabilityForestEntry :: EventNode x -> PreorderNumber -> ReachabilityTreeParent x -> IO (ReachabilityForestEntry x)
newReachabilityForestEntry node number reachabilityTreeParent =
  ReachabilityForestEntry number reachabilityTreeParent
    <$> newIORef (ReachabilityTreeChildren IntMap.empty 0 0)
    <*> eventNodeWeakPointer node
    <*> newLinkCutNode (eventNodeMembership node)

-- | Cuts the node from its reachability tree parent, and deletes its entry
-- among the parent's children.
leaveReachabilityTreeParent :: ReachabilityForestEntry x -> IO ()
leaveReachabilityTreeParent entry = case entryReachabilityTreeParent entry of
  ReachabilityTreeParent (ReachabilityTreeChildKey key) parentRef -> do
    cut $ entryLinkCutNode entry
    readIORef parentRef >>= \case
      InReachabilityForest reachabilityTreeParentEntry -> modifyIORef' (entryReachabilityTreeChildren reachabilityTreeParentEntry) $ \children ->
        children {childEntries = IntMap.delete key $ childEntries children}
      _ -> error "leaveReachabilityTreeParent: the reachability tree parent is not in the reachability forest"
  _ -> pure ()

-- | Call it when the node has no live reachability tree children.
leaveReachabilityForest :: IORef (ReachabilityForestMembership x) -> ReachabilityForestEntry x -> IO ()
leaveReachabilityForest membershipRef entry = do
  leaveReachabilityTreeParent entry
  writeIORef membershipRef $! case entryReachabilityTreeParent entry of
    NodeIsRootEvent -> RootEventNotInReachabilityForest
    _ -> NotInReachabilityForest $ entryPreorderNumber entry

addReachabilityTreeChild :: ReachabilityForestEntry x -> ReachabilityTreeChildKey -> ReachabilityTreeChild x -> IO ()
addReachabilityTreeChild entry (ReachabilityTreeChildKey key) child = do
  children <- readIORef $ entryReachabilityTreeChildren entry
  when (childInsertsSincePrune children >= childCountAfterPrune children) $
    pruneCollectedReachabilityTreeChildren entry
  modifyIORef' (entryReachabilityTreeChildren entry) $ \(ReachabilityTreeChildren entries inserts count) ->
    ReachabilityTreeChildren (IntMap.insert key child entries) (succ inserts) count

-- | Takes the collected children out of the reachability forest, which
-- deletes their entries.
pruneCollectedReachabilityTreeChildren :: ReachabilityForestEntry x -> IO ()
pruneCollectedReachabilityTreeChildren entry = do
  ReachabilityTreeChildren entries _ _ <- readIORef $ entryReachabilityTreeChildren entry
  for_ entries $ \(ReachabilityTreeChild weak reachabilityTreeChildMembershipRef) ->
    whenM (isNothing <$> deRefWeak weak) $
      removeCollectedNodeFromReachabilityForest reachabilityTreeChildMembershipRef
  modifyIORef' (entryReachabilityTreeChildren entry) $ \(ReachabilityTreeChildren remaining _ _) ->
    ReachabilityTreeChildren remaining 0 (IntMap.size remaining)

removeCollectedNodeFromReachabilityForest :: IORef (ReachabilityForestMembership x) -> IO ()
removeCollectedNodeFromReachabilityForest membershipRef =
  readIORef membershipRef >>= \case
    InReachabilityForest entry -> leaveReachabilityForest membershipRef entry
    _ -> pure ()

hasLiveReachabilityTreeChild :: ReachabilityForestEntry x -> IO Bool
hasLiveReachabilityTreeChild entry = do
  ReachabilityTreeChildren entries _ _ <- readIORef $ entryReachabilityTreeChildren entry
  IntMap.foldr (\(ReachabilityTreeChild weak _) rest -> (isJust <$> deRefWeak weak) ||^ rest) (pure False) entries

-- | Takes a dead node out of the reachability forest. Its reachability tree
-- children lose their reachability tree path, so they search again in
-- 'markUnreachableNodesDead'.
leaveReachabilityForestAndQueueChildren :: RootEventSearchState x -> EventNode x -> IO ()
leaveReachabilityForestAndQueueChildren env node =
  readIORef membershipRef >>= \case
    InReachabilityForest entry -> do
      ReachabilityTreeChildren entries _ _ <- readIORef $ entryReachabilityTreeChildren entry
      for_ entries $ \(ReachabilityTreeChild weak reachabilityTreeChildMembershipRef) ->
        deRefWeak weak >>= \case
          Just childNode -> dropReachabilityTreeParent env childNode
          Nothing -> removeCollectedNodeFromReachabilityForest reachabilityTreeChildMembershipRef
      leaveReachabilityForest membershipRef entry
    _ -> pure ()
  where
    membershipRef = eventNodeMembership node

-- | Cuts a node from its reachability tree parent and queues it, so that
-- 'markUnreachableNodesDead' looks for another path from the node to a root
-- event. The node keeps its reachability tree children.
dropReachabilityTreeParent :: RootEventSearchState x -> EventNode x -> IO ()
dropReachabilityTreeParent env node =
  readIORef (eventNodeMembership node) >>= \case
    InReachabilityForest entry -> case entryReachabilityTreeParent entry of
      ReachabilityTreeParentLost -> pure ()
      _ -> do
        leaveReachabilityTreeParent entry
        writeIORef (eventNodeMembership node) $!
          InReachabilityForest entry {entryReachabilityTreeParent = ReachabilityTreeParentLost}
        modifyIORef' (rootEventSearchNodesToRelink env) (node :)
    _ -> pure ()

-- | 'changeHeightToDead' already dropped the node's reachability tree parent if
-- it died.
parentsDied :: forall x. HasSpiderTimeline x => EventNode x -> IO ()
parentsDied = queueIfCandidate $ rootEventSearchState @x

parentsRemoved :: forall x. HasSpiderTimeline x => EventNode x -> [EventNode x] -> IO ()
parentsRemoved node removedParents = do
  dropReachabilityTreeParentIfLost env node $ \reachabilityTreeParentRef ->
    pure $ any ((== reachabilityTreeParentRef) . eventNodeMembership) removedParents
  queueIfCandidate env node
  where
    env = rootEventSearchState @x

-- | Call this when a node got new parents in place of others, and the caller
-- can't list the ones that it lost. A new node reports its first parents this
-- way, and an unsubscribed node, whose 'anyParent' finds nothing, its
-- loss of all of them.
parentsReplaced :: forall x. HasSpiderTimeline x => EventNode x -> IO ()
parentsReplaced node = do
  -- 'anyParent' can visit read sets ('searchReadSet'), which needs
  -- 'startSearch' and 'withUnreachableVertexCache'.
  dropReachabilityTreeParentIfLost env node $ \reachabilityTreeParentRef -> withUnreachableVertexCache env $ do
    startSearch env
    not <$> anyParent node (\parent -> pure $! eventNodeMembership parent == reachabilityTreeParentRef)
  queueIfCandidate env node
  where
    env = rootEventSearchState @x

{-# INLINE dropReachabilityTreeParentIfLost #-}
dropReachabilityTreeParentIfLost :: RootEventSearchState x -> EventNode x -> (IORef (ReachabilityForestMembership x) -> IO Bool) -> IO ()
dropReachabilityTreeParentIfLost env node lostReachabilityTreeParent =
  readIORef (eventNodeMembership node) >>= \case
    InReachabilityForest entry
      | ReachabilityTreeParent _ reachabilityTreeParentRef <- entryReachabilityTreeParent entry ->
          whenM (lostReachabilityTreeParent reachabilityTreeParentRef) $
            dropReachabilityTreeParent env node
    _ -> pure ()

-- | Queues a candidate outside the reachability forest for a root event search.
-- A candidate in the forest doesn't need one: its reachability tree root is a
-- root event or a queued node, and a failed search from that node queues its
-- reachability tree children.
queueIfCandidate :: RootEventSearchState x -> EventNode x -> IO ()
queueIfCandidate env node =
  whenM (needsRootEventSearch node) $
    readIORef (eventNodeMembership node) >>= \case
      NotInReachabilityForest _ -> modifyIORef' (rootEventSearchNodesToRelink env) (node :)
      _ -> pure ()

-- | Runs the root event searches that the changes of the graph need, and marks
-- each candidate that no root event reaches dead. Marking a node dead makes more changes,
-- so this repeats until none is left. Call it between changes of the graph,
-- such as at the end of a frame.
markUnreachableNodesDead :: HasSpiderTimeline x => RootEventSearchState x -> IO ()
markUnreachableNodesDead env = do
  nodesToRelink <- readIORef $ rootEventSearchNodesToRelink env
  unless (null nodesToRelink) $ runQueuedWork env

-- | Not inlined, so that 'markUnreachableNodesDead' doesn't allocate these
-- closures when nothing is queued.
{-# NOINLINE [0] runQueuedWork #-}
{-# SPECIALIZE runQueuedWork :: RootEventSearchState Global -> IO () #-}
runQueuedWork :: forall x. HasSpiderTimeline x => RootEventSearchState x -> IO ()
runQueuedWork env = withUnreachableVertexCache env runQueue
  where
    runQueue = do
      nodesToRelink <- readIORef $ rootEventSearchNodesToRelink env
      unless (null nodesToRelink) $ do
        writeIORef (rootEventSearchNodesToRelink env) []
        for_ nodesToRelink relink
        runQueue
    -- A node that no root event reaches is marked dead when it is a candidate, and
    -- otherwise leaves the reachability forest.
    relink :: EventNode x -> IO ()
    relink node =
      readIORef (eventNodeMembership node) >>= \case
        -- The node was queued by 'queueIfCandidate', or a prune took the node
        -- out of the reachability forest after it dropped its reachability
        -- tree parent.
        NotInReachabilityForest _ ->
          unlessDead (eventNodeHeightRef node) ()
            $ whenM (needsRootEventSearch node)
            $ searchFrom True
        InReachabilityForest entry
          | ReachabilityTreeParentLost <- entryReachabilityTreeParent entry -> do
              isCandidate <- needsRootEventSearch node
              -- A node that isn't a candidate needs a reachability tree path
              -- only for its reachability tree children.
              needsPath <- pure isCandidate ||^ hasLiveReachabilityTreeChild entry
              if needsPath
                then searchFrom isCandidate
                else leaveReachabilityForest (eventNodeMembership node) entry
          -- The relink of another node went through this node and gave it a
          -- reachability tree parent.
          | otherwise -> pure ()
        RootEventNotInReachabilityForest -> pure ()
      where
        searchFrom isCandidate =
          searchForRootEvent env ($ node) >>= \case
            Just path -> addPathToReachabilityForest env Nothing path
            Nothing
              | isCandidate -> markUnreachableNodeDead node
              | otherwise -> leaveReachabilityForestAndQueueChildren env node

-- | Fails when queued root event searches or relinks are left, or when the
-- unreachable vertex cache isn't empty outside 'withUnreachableVertexCache'.
checkNoPendingReachabilityWork :: RootEventSearchState x -> IO ()
checkNoPendingReachabilityWork env = do
  nodesToRelink <- readIORef $ rootEventSearchNodesToRelink env
  unless (null nodesToRelink) $
    error "checkNoPendingReachabilityWork: nodes wait for a root event search or a relink"
  unreachableVertexCache <- readIORef $ rootEventSearchUnreachableVertexCache env
  unless (nullPreorderNumberIntervals unreachableVertexCache) $
    error "checkNoPendingReachabilityWork: the unreachable vertex cache isn't empty outside withUnreachableVertexCache"
