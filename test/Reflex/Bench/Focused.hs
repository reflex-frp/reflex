{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Reflex.Bench.Focused where

import Control.Applicative
import Control.DeepSeq
import Control.Monad
import Control.Monad.Fix
import Control.Monad.Identity
import Control.Monad.Trans.Class (lift)
import qualified Data.Dependent.Map as DMap
import Data.Functor.Misc
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.List
import Data.List.Split
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe
import Data.Monoid
import Data.Traversable (for, traverse)
import Data.Tuple
import Data.Word
import Prelude hiding (concat, sum)

import Reflex
import Reflex.TestPlan

mergeTree :: Num a => (Monoid (f [a]), Functor f) => Int -> [f a] -> f a
mergeTree n es
  | length es <= n = sum' es
  | otherwise = mergeTree n subTrees
  where
    merges = chunksOf n es
    subTrees = map sum' merges
    sum' = fmap sum . mconcat . fmap (fmap (: []))

mergeListDyn :: Reflex t => [Dynamic t a] -> Dynamic t [a]
mergeListDyn = mconcat . fmap (fmap pure)

mergeTreeDyn :: (Num a, Reflex t) => Int -> [Dynamic t a] -> Dynamic t a
mergeTreeDyn n dyns
  | length dyns <= n = sumDyns dyns
  | otherwise = mergeTreeDyn n $ fmap sumDyns merges
  where
    merges = chunksOf n dyns
    sumDyns = fmap sum . mergeListDyn

-- N events all firing for N frames
continuous :: TestPlan t m => Word -> Word -> m [Event t Word]
continuous n frames = for [1 .. n] $ \i -> plan $ (,i) <$> [1 .. frames]

-- Fire N events once every P frames for total N frames (interspersed evenly)
occasional :: TestPlan t m => Word -> Word -> Word -> m [Event t Word]
occasional n period frames = traverse plan $ zipWith occs [1 ..] phases
  where
    phases = take (fromIntegral n) $ cycle [1 .. period]
    occs i phase = (,i) <$> [1, phase + 1 .. frames]

-- Event which never fires (but isn't 'never')
never' :: TestPlan t m => m (Event t Word)
never' = plan []

-- Event which fires once on first frame
event :: TestPlan t m => m (Event t Word)
event = plan [(1, 0)]

-- Event which fires constantly over N frames
events :: TestPlan t m => Word -> m (Event t Word)
events n = plan $ (\i -> (i, i)) <$> [1 .. n]

-- N events all originating from one event
fmapFan :: Reflex t => Word -> Event t Word -> [Event t Word]
fmapFan n e = (\i -> (+ i) <$> e) <$> [1 .. n]

-- Make a fan using the value in the event converting it to a singleton Map
-- use a fan of size n (key is the value mod n)
fanMerge :: Reflex t => Word -> Event t Word -> Event t Word
fanMerge n e = leftmost $ s <$> [0 .. n - 1]
  where
    s k = select f (Const2 k)
    f = fan (toMap <$> e)
    toMap k = DMap.singleton (Const2 $ k `mod` n) (Identity k)

fanIntMerge :: Reflex t => Word -> Event t Word -> Event t Word
fanIntMerge n e = leftmost $ s <$> [0 .. n - 1]
  where
    s k = selectInt f (fromIntegral k)
    f = fanInt (toIntMap <$> e)
    toIntMap k = IntMap.singleton (fromIntegral $ k `mod` n) k

-- Dumb version of the above using simple fmapMaybe to filter
fmapFanMerge :: Reflex t => Word -> Event t Word -> Event t Word
fmapFanMerge n e = leftmost $ s <$> [0 .. n - 1]
  where
    s k = flip fmapMaybe e $ \j ->
      if k == j `mod` n
        then Just k
        else Nothing

-- Create an Event with a Map which is dense to size N
denseMap :: TestPlan t m => Word -> m (Event t (Map Word Word))
denseMap n = plan [(1, m)]
  where
    m = Map.fromList $ zip [1 .. n] [1 .. n]

iter :: (a -> a) -> Word -> a -> a
iter _ 0 a = a
iter f n a = iter f (n - 1) (f a)

iterM :: Monad m => (a -> m a) -> Word -> a -> m a
iterM _ 0 a = return a
iterM f n a = iterM f (n - 1) =<< f a

fmapChain :: Functor f => Word -> f Word -> f Word
fmapChain = iter (fmap (+ 1))

mapDynChain :: (Reflex t, MonadHold t m) => Word -> Dynamic t Word -> m (Dynamic t Word)
mapDynChain = iterM (return . fmap (+ 1))

{- HLINT ignore joinDynChain "Use =<<" -}
joinDynChain :: (Reflex t, MonadHold t m) => Word -> Dynamic t Word -> m (Dynamic t Word)
joinDynChain = iterM (\d -> return $ join $ fmap (const d) d)

holdDynChain :: (Reflex t, MonadHold t m) => Word -> Dynamic t Word -> m (Dynamic t Word)
holdDynChain = iterM (\d -> sample (current d) >>= flip holdDyn (updated d))

buildDynChain :: (Reflex t, MonadHold t m) => Word -> Dynamic t Word -> m (Dynamic t Word)
buildDynChain =
  iterM
    ( \d -> do
        let b = fmap (+ 1) (current d)
            e = fmap (* 2) (updated d)
        buildDynamic (sample b) e
    )

combineDynChain :: (Reflex t, MonadHold t m) => Word -> Dynamic t Word -> m (Dynamic t Word)
combineDynChain = iterM (\d -> return $ zipDynWith (+) d d)

pingPong :: (Reflex t, MonadHold t m, MonadFix m) => Event t a -> Event t a -> m (Event t a)
pingPong e1 e2 = do
  rec d <- foldDyn (const swap) (e1, e2) e
      let e = switch (fst <$> current d)
  return e

switchFactors :: (Reflex t, MonadHold t m) => Word -> Event t Word -> m (Event t Word)
switchFactors 0 e = return e
switchFactors i e = do
  b <- hold ((+ 1) <$> e) (e <$ ffilter ((== 0) . (i `mod`)) e)
  switchFactors (i - 1) (switch b)

switchChain :: (Reflex t, MonadHold t m, MonadFix m) => Word -> Event t Word -> m (Event t Word)
switchChain = iterM (\e -> pingPong e ((+ 1) <$> e))

switchChain2 :: (Reflex t, MonadHold t m, MonadFix m) => Word -> Event t Word -> m (Event t Word)
switchChain2 = iterM (\e -> pingPong e ((+ 1) <$> leftmost [e, e]))

switchPromptlyChain :: (Reflex t, MonadHold t m) => Word -> Event t Word -> m (Event t Word)
switchPromptlyChain = iterM $ \e ->
  switchPromptlyDyn <$> holdDyn e (e <$ e)

-- Like switchPromptlyChain, but each level alternates between two distinct
-- events instead of re-assigning the one it already holds: the two chains
-- bracket implementations that reuse the current subscription when the
-- switched-to event is unchanged (switchPromptlyChain rewards such reuse
-- maximally; this chain never allows it).
switchPromptlyChain2 :: (Reflex t, MonadHold t m, MonadFix m) => Word -> Event t Word -> m (Event t Word)
switchPromptlyChain2 = iterM $ \e -> do
  d <- foldDyn (const swap) (e, (+ 1) <$> e) e
  return $ switchPromptlyDyn (fst <$> d)

-- | Switches over a behavior that can't change, which only pass on their
-- event.
switchConstantChain :: Reflex t => Word -> Event t Word -> Event t Word
switchConstantChain = iter (switch . constant)

-- | Switches over a hold whose update event is 'never', so the hold is
-- constant once its init has run.
switchHoldNeverChain :: (Reflex t, MonadHold t m) => Word -> Event t Word -> m (Event t Word)
switchHoldNeverChain = iterM (`switchHold` never)

coinChain :: Reflex t => Word -> Event t Word -> Event t Word
coinChain = iter $ \e -> coincidence (e <$ e)

headEChain :: (Reflex t, MonadHold t m) => Word -> Event t Word -> m (Event t Word)
headEChain = iterM headE

headEFan :: (Reflex t, MonadHold t m) => Word -> Event t Word -> m (Event t Word)
headEFan n e = mergeTree 8 <$> traverse headE (fmapFan n e)

headEShared :: (Reflex t, MonadHold t m) => Word -> Event t Word -> m (Event t Word)
headEShared n e = mergeTree 8 . fmapFan n <$> headE e

fanMergeChain :: Reflex t => Word -> Word -> Event t Word -> Event t Word
fanMergeChain width = iter $ fanMerge width

fanIntMergeChain :: Reflex t => Word -> Word -> Event t Word -> Event t Word
fanIntMergeChain width = iter $ fanIntMerge width

fmapFanMergeChain :: Reflex t => Word -> Word -> Event t Word -> Event t Word
fmapFanMergeChain width = iter $ fmapFanMerge width

-- | Data type for a collection (a map) which is updated by providing differences
data UpdatedMap t k a = UpdatedMap (Map k a) (Event t (Map k (Maybe a)))

-- This will hopefully become a primitive (faster!)
switchMergeEvents :: (MonadFix m, MonadHold t m, Reflex t, Ord k) => UpdatedMap t k (Event t a) -> m (Event t (Map k a))
switchMergeEvents mapChanges = switch . fmap mergeMap <$> holdMap mapChanges

-- switchMergeMaybe :: (MonadFix m, MonadHold t m, Reflex t, Ord k) =>  UpdatedMap t k (Event t a)  -> m (Event t (Map k a))
-- switchMergeMaybe (UpdatedMap initial changes) = switchMergeMap initial (fmap (fromMaybe never) <$> changes)

switchMergeBehaviors :: forall a t m k. (MonadFix m, MonadHold t m, Reflex t, Ord k) => UpdatedMap t k (Behavior t a) -> m (Behavior t (Map k a))
switchMergeBehaviors mapChanges = pull . joinMap <$> holdMap mapChanges
  where
    joinMap m = traverse sample =<< sample m

-- | Turn an UpdatedMap into a Dynamic by applying the differences to the initial value
holdMapDyn :: (Reflex t, MonadHold t m, MonadFix m, Ord k) => UpdatedMap t k a -> m (Dynamic t (Map k a))
holdMapDyn (UpdatedMap initial changes) = foldDyn (flip (Map.foldrWithKey modify)) initial changes
  where
    modify k Nothing items = Map.delete k items
    modify k (Just item) items = Map.insert k item items

-- | Hold an UpdatedMap as a behavior by applying differences to the initial value
holdMap :: (Reflex t, MonadHold t m, MonadFix m, Ord k) => UpdatedMap t k a -> m (Behavior t (Map k a))
holdMap = (current <$>) . holdMapDyn

increasingMerge :: TestPlan t m => [a] -> m (UpdatedMap t Int a)
increasingMerge xs = do
  e <- planList (zipWith Map.singleton [1 ..] (Just <$> xs) <> [reset])
  return (UpdatedMap Map.empty e)
  where
    reset = Map.fromList $ zip [1 ..] (Nothing <$ xs)

decreasingMerge :: TestPlan t m => [a] -> m (UpdatedMap t Int a)
decreasingMerge xs = do
  e <- planList (zipWith Map.singleton [1 ..] (Nothing <$ xs) <> [reset])
  return (UpdatedMap initial e)
  where
    initial = Map.fromList $ zip [1 ..] xs
    reset = Just <$> initial

modifyMerge :: TestPlan t m => [a] -> m (UpdatedMap t Int a)
modifyMerge xs = do
  e <- planList $ zipWith Map.singleton [1 ..] (Just <$> xs)
  return (UpdatedMap initial e)
  where
    initial = Map.fromList $ zip [1 ..] xs

countMany :: (Reflex t, MonadHold t m, MonadFix m) => [Event t a] -> m [Behavior t Int]
countMany = traverse (fmap current . count)

countManyDyn :: (Reflex t, MonadHold t m, MonadFix m) => [Event t a] -> m [Dynamic t Int]
countManyDyn = traverse count

-- Given a function which creates a sub-network (from a single event)
-- Create a plan which uses a switch to substitute it
switches :: TestPlan t m => Word -> (forall n. (MonadHold t n, MonadFix n) => Event t Word -> n (Event t a)) -> m (Event t a)
switches numFrames f = do
  es <- events numFrames
  switch <$> hold never (makeEvents es)
  where
    makeEvents es = pushAlways (\n -> f (fmap (+ n) es)) es

-- Two sets of benchmarks, one which we're interested in testing subscribe time (as well as time to fire frames)
-- the other, which we're only interested in time for running frames
subscribing :: Word -> Word -> [(String, TestCase)]
subscribing n frames =
  [ testSub "fmapFanMerge" $ return . mergeList . fmapFan n
  , testSub "fanMerge" $ return . fanMerge n
  , testSub "fanIntMerge" $ return . fanIntMerge n
  , testSub "fmapFan/mergeTree" $ return . mergeTree 8 . fmapFan n
  , testSub "fmapChain" $ return . fmapChain n
  , testSub "switchChain" $ switchChain n
  , testSub "switchPromptlyChain" $ switchPromptlyChain n
  , testSub "switchPromptlyChain2" $ switchPromptlyChain2 n
  , testSub "switchFactors" $ switchFactors n
  , testSub "switchConstantChain" $ return . switchConstantChain n
  , testSub "switchHoldNeverChain" $ switchHoldNeverChain n
  , testSub "coincidenceChain" $ return . coinChain n
  ]
  where
    testSub :: (Eq a, Show a, NFData a) => String -> (forall t n. (Reflex t, MonadHold t n, MonadFix n) => Event t Word -> n (Event t a)) -> (String, TestCase)
    testSub name test = testE name (switches frames test)

-- Set of benchmarks to compare headE implementations. The networks are
-- rebuilt (and their input fires, spending every headE) on each frame, so
-- creation, frame-end init, subscription and spend/teardown are all measured.
headEs :: Word -> Word -> [(String, TestCase)]
headEs n frames =
  [ testSub "headEChain" $ headEChain n
  , testSub "headEFan" $ headEFan n
  , testSub "headEShared" $ headEShared n
  ]
  where
    testSub :: (Eq a, Show a, NFData a) => String -> (forall t n. (Reflex t, MonadHold t n, MonadFix n) => Event t Word -> n (Event t a)) -> (String, TestCase)
    testSub name test = testE name (switches frames test)

-- Set of benchmark to test specifically merging dynamic collections
-- a pattern which occurs frequently in reflex-dom collections
merging :: Word -> [(String, TestCase)]
merging n =
  [ testE "static events" $ mergeList <$> sparse
  , testE "increasing events" $ switchMergeEvents =<< increasingMerge =<< sparse
  , testE "decreasing events" $ switchMergeEvents =<< decreasingMerge =<< sparse
  , testE "modify events" $ switchMergeEvents =<< modifyMerge =<< sparse
  , testB "static behaviors" $ pull . traverse sample <$> counters
  , testB "increasing behaviors" $ switchMergeBehaviors =<< increasingMerge =<< counters
  , testB "decreasing behaviors" $ switchMergeBehaviors =<< decreasingMerge =<< counters
  , testB "modify behaviors" $ switchMergeBehaviors =<< modifyMerge =<< counters
  -- , testE "increasing events/switchMerge"    $ switchMergeMaybe =<< increasingMerge =<< sparse
  -- , testE "decreasing events/switchMerge"    $ switchMergeMaybe =<< decreasingMerge =<< sparse
  -- , testE "modify events/switchMerge"        $ switchMergeMaybe =<< modifyMerge =<< sparse
  ]
  where
    sparse :: TestPlan t m => m [Event t Word]
    sparse = fmap (fmap (+ 1)) <$> occasional n 8 n

    counters :: TestPlan t m => m [Behavior t Int]
    counters = countMany =<< sparse

-- | Merges of n events whose parents change in every frame. The patch of
-- frame i removes the parent of each key k with odd (k + i) and adds a parent
-- for each key k with even (k + i), so every frame changes every key.
mergePatches :: Word -> [(String, TestCase)]
mergePatches n =
  [ testE "mergeMapIncremental" $ do
      e <- events 10
      parents <- holdIncremental Map.empty $ mapPatch e <$> e
      return $ fmapCheap sum $ mergeMapIncremental parents
  , testE "mergeIntIncremental" $ do
      e <- events 10
      parents <- holdIncremental IntMap.empty $ intMapPatch e <$> e
      return $ fmapCheap sum $ mergeIntIncremental parents
  ]
  where
    keyParent :: Reflex t => Event t Word -> Word -> Word -> Maybe (Event t Word)
    keyParent e i k = if even (k + i) then Just ((+ k) <$> e) else Nothing
    mapPatch :: Reflex t => Event t Word -> Word -> PatchMap Word (Event t Word)
    mapPatch e i = PatchMap $ Map.fromList [(k, keyParent e i k) | k <- [0 .. n - 1]]
    intMapPatch :: Reflex t => Event t Word -> Word -> PatchIntMap (Event t Word)
    intMapPatch e i = PatchIntMap $ IntMap.fromList [(fromIntegral k, keyParent e i k) | k <- [0 .. n - 1]]

eventWriters :: Word -> [(String, TestCase)]
eventWriters n =
  [ testE "firing" $ fmapCheap sum <$> (tellMany =<< events 10)
  , testE "subscribing" $ switches 10 (fmap (fmapCheap sum) . tellMany)
  ]
  where
    tellMany :: (Reflex t, Monad m) => Event t Word -> m (Event t [Word])
    tellMany e = fmap snd $ runEventWriterT $ forM_ [1 .. n] $ \i -> tellEvent $ fmapCheap ((: []) . (+ i)) e

fans :: Word -> [(String, TestCase)]
fans n =
  [ testE "fanMapChain" $ fanMergeChain n 10 <$> e
  , testE "fanIntMapChain" $ fanIntMergeChain n 10 <$> e
  , testE "fmapFanMapChain" $ fmapFanMergeChain n 10 <$> e
  , testE "fanMerge" $ fanMerge n <$> events n
  , testE "fanIntMerge" $ fanIntMerge n <$> events n
  , testE "fmapFanMerge" $ fmapFanMerge n <$> events n
  , testE "triggerMerge" $ leftmost <$> for [1 .. n] (\i -> plan [(i, i)])
  ]
  where
    e :: TestPlan t m => m (Event t Word)
    e = events 100

dynamics :: Word -> [(String, TestCase)]
dynamics n =
  [ testE "mapDynChain" $ fmap updated $ mapDynChain n =<< d
  , testE "joinDynChain" $ fmap updated $ joinDynChain n =<< d
  , testE "holdDynChain" $ fmap updated $ holdDynChain n =<< d
  , testE "buildDynChain" $ fmap updated $ buildDynChain n =<< d
  , testE "combineDynChain" $ fmap updated $ combineDynChain n =<< d
  , testE "dense mergeTree" $ fmap (updated . mergeTreeDyn 8) dense
  , testE "sparse mergeTree" $ fmap (updated . mergeTreeDyn 8) sparse
  , testE "mergeDyn" $ fmap (updated . fmap sum . mergeListDyn) sparse
  ]
  where
    d :: TestPlan t m => m (Dynamic t Word)
    d = count =<< events 10

    sparse, dense :: TestPlan t m => m [Dynamic t Int]
    sparse = countManyDyn =<< occasional n 8 16
    dense = countManyDyn =<< continuous n 2

firing :: Word -> [(String, TestCase)]
firing n =
  [ testE "fmapChain" $ fmapChain n <$> e
  , testE "switchChain2" $ switchChain2 n =<< e
  , testE "switchPromptlyChain" $ switchPromptlyChain n =<< e
  , testE "switchPromptlyChain2" $ switchPromptlyChain2 n =<< e
  , testE "switchFactors" $ switchFactors n =<< e
  , testE "switchConstantChain" $ switchConstantChain n <$> e
  , testE "switchHoldNeverChain" $ switchHoldNeverChain n =<< e
  , testE "coincidenceChain" $ coinChain n <$> e
  , testE "dense mergeTree" $ mergeTree 8 <$> dense
  , testE "sparse mergeTree" $ mergeTree 8 <$> sparse
  , -- Triggers test failure in Spider
    -- , testE "runFrame"               $ events n

    testB "sum counters" $ do
      counts <- counters
      return $ pull $ sum <$> traverse sample counts
  , testB "pullChain" $ fmapChain n . current <$> (count =<< events 4)
  , testB "pullChain2" $ do
      es <- events 4
      e' <- plan [(0, ())]

      b <-
        hold (constant 0) $
          pushAlways (const $ fmapChain n <$> hold 0 es) e'

      return (join b)
  , testB "counters/pullTree" $ mergeTree 8 <$> counters
  ]
  where
    e :: TestPlan t m => m (Event t Word)
    e = events 10

    dense, sparse :: TestPlan t m => m [Event t Word]
    dense = continuous n 2
    sparse = occasional n 8 16

    counters :: TestPlan t m => m [Behavior t Int]
    counters = countMany =<< sparse

-- Stress-test sampling a single behavior through a large, shared set of pulls,
-- exercising the invalidator-list pruning path.
sharedInvalidators :: Word -> [(String, TestCase)]
sharedInvalidators width =
  [ testB "sumPulls" $ do
      b <- current <$> (count @_ @_ @Int =<< events 10)
      let ps = [(+ fromIntegral i) <$> b | i <- [1 .. width]]
      return $ pull $ sum <$> traverse sample ps
  ]

-- | Benchmarks for event death.
eventsDying :: Word -> [(String, TestCase)]
eventsDying n =
  [ testE "merge-of-events-that-can-occur-baseline" $ mergeList <$> eventsThatCanOccur
  , testE "merge-over-never" $
      switches frames $
        \e -> return $ mergeList (e : replicate (fromIntegral n) never)
  , testE "dmap-merge-over-never" $
      switches frames $
        \e -> return $ mergeMap (Map.insert 0 e neverMap)
  , testE "oneshot-merge" $ switchesKeepingPrevious frames $ \e -> do
      next <- tailE e
      fmapCheap sum . mergeList <$> forM [1 .. n] (\i -> headE (fmapCheap (+ i) next))
  , testE "switch-to-never-merge" $ switchesKeepingPrevious frames $ \e -> do
      next <- tailE e
      fmapCheap sum . mergeList <$> forM [1 .. n] (\i -> toNever (fmapCheap (+ i) next))
  , testE "switches-with-dead-parent-and-unrelated-events-dying" $ do
      e <- events frames
      silent <- plan []
      stop <- headE e
      switchesWithDeadCurrentParent <- forM [1 .. n] $ \i -> do
        currentParentHold <- hold (fmapCheap (+ i) stop) (fmapCheap (const never) silent)
        pure (switch currentParentHold)
      pure $ leftmost (oneDyingPerFrame e : switchesWithDeadCurrentParent)
  , testE "collections-emptied-every-other-frame" $ collectionsEmptiedEveryOtherFrame True
  , testE "collections-emptied-every-other-frame-baseline" $ collectionsEmptiedEveryOtherFrame False
  , testE "switches-on-never" $ rebuiltSwitches True
  , testE "switches-on-event-that-can-occur-baseline" $ rebuiltSwitches False
  , testE "switches-over-wide-merge-of-roots" $ switchesOverWideMerge n
  , testE "switches-with-path-through-dying-headE" $ switchesWithPathThroughDyingHeadE n fixedSize
  , testE "emptied-collections" $ emptiedCollections n fixedSize
  , testE "emptied-collections-over-long-chain" $ emptiedCollections fixedSize n
  , -- The current parent depends on @i@ and on a sampled value, so that GHC
    -- doesn't share the switches.
    testE "switches-over-frozen-pull" $ do
      frozenPull <- frozenPullOverHolds n
      switches frames $ \e -> do
        frozenValue <- sample frozenPull
        pure $ leftmost (e : [switch (fmapCheap (+ (frozenValue + i)) never <$ frozenPull) | i <- [1 .. n]])
  , testE "readers-of-frozen-pull" $ do
      frozenPull <- frozenPullOverHolds n
      switches frames $ \e ->
        pure $
          pushAlways
            (\occurrence -> (occurrence +) . sum <$> forM [1 .. n] (\i -> sample ((+ (occurrence + i)) <$> frozenPull)))
            e
  , testE "rebuilt-switch-on-path-of-registered-switches" rebuiltSwitchOnPathOfRegisteredSwitches
  , testE "empty-collections-patched-every-frame" $ emptyCollectionsPatchedEveryFrame n fixedSize
  , testE "empty-collections-patched-every-frame-over-long-chain" $ emptyCollectionsPatchedEveryFrame fixedSize n
  , testE "switches-through-unreachable-ring" $ do
      silent <- never'
      switches frames $ \e -> do
        rec ringStart <- switch <$> hold never (fmapCheap (const never) ringEnd)
            ringEnd <- iterM (\previous -> switch <$> hold never (fmapCheap (const never) previous)) (n - 1) ringStart
        readers <- forM [1 .. fixedSize] $ \i ->
          switch <$> hold never (fmapCheap (const never) (leftmost [fmapCheap (+ i) ringEnd, fmapCheap (+ i) silent]))
        pure $ leftmost (e : readers)
  ]
  where
    frames :: Word
    frames = 10

    eventsThatCanOccur :: TestPlan t m => m [Event t Word]
    eventsThatCanOccur = continuous n frames

    neverMap :: Reflex t => Map Int (Event t Word)
    neverMap = Map.fromList [(i, never) | i <- [1 .. fromIntegral n]]

    toNever :: (Reflex t, MonadHold t m) => Event t Word -> m (Event t Word)
    toNever e = do
      stop <- headE e
      d <- holdDyn e (never <$ stop)
      return (switchDyn d)

    oneDyingPerFrame :: Reflex t => Event t Word -> Event t Word
    oneDyingPerFrame e = pushAlways (\occurrence -> do _ <- headE e; pure occurrence) e

    fixedSize :: Word
    fixedSize = 100

    rebuiltSwitches :: TestPlan t m => Bool -> m (Event t Word)
    rebuiltSwitches startsNever = do
      silent <- never'
      let chain = mergeChain 20 silent
      switches frames $ \e -> do
        newSwitches <- forM [1 .. n] $ \i -> do
          let initialParent = if startsNever then never else fmapCheap (+ i) silent
          currentParentHold <- hold initialParent (fmapCheap (const never) chain)
          pure (switch currentParentHold)
        pure $ leftmost (e : newSwitches)

    switchesOverWideMerge :: TestPlan t m => Word -> m (Event t Word)
    switchesOverWideMerge parentCount = do
      roots <- replicateM (fromIntegral parentCount) never'
      let holdUpdate = leftmost roots
      switches frames $ \e -> do
        switchesWithDeadCurrentParent <-
          replicateM (fromIntegral fixedSize) $ switch <$> hold never (fmapCheap (const never) holdUpdate)
        pure $ leftmost (e : switchesWithDeadCurrentParent)

    rebuiltSwitchOnPathOfRegisteredSwitches :: forall t m. TestPlan t m => m (Event t Word)
    rebuiltSwitchOnPathOfRegisteredSwitches = do
      silent <- never'
      let holdUpdate = fmapCheap (const never) (mergeChain 20 silent)
          switchWithDeadCurrentParent :: MonadHold t m' => m' (Event t Word)
          switchWithDeadCurrentParent = switch <$> hold never holdUpdate
      registeredSwitches <- replicateM (fromIntegral n) switchWithDeadCurrentParent
      rebuiltSwitch <- switches frames $ \e -> do
        newSwitch <- switchWithDeadCurrentParent
        pure $ leftmost [e, newSwitch]
      pure $ leftmost (rebuiltSwitch : registeredSwitches)

    switchesWithPathThroughDyingHeadE :: TestPlan t m => Word -> Word -> m (Event t Word)
    switchesWithPathThroughDyingHeadE switchCount chainLength = do
      silent <- never'
      let chain = mergeChain chainLength silent
      switchesKeepingPrevious frames $ \e -> do
        oneShot <- headE =<< tailE e
        let holdUpdate = leftmost [oneShot, chain]
        switchesWithDeadCurrentParent <-
          replicateM (fromIntegral switchCount) $ switch <$> hold never (fmapMaybe (const Nothing) holdUpdate)
        pure $ leftmost (e : switchesWithDeadCurrentParent)

    -- Each change event depends on the key, so that GHC doesn't share one merge.
    emptiedCollections :: TestPlan t m => Word -> Word -> m (Event t Word)
    emptiedCollections collectionCount chainLength = do
      silent <- never'
      let chain = mergeChain chainLength silent
      switchesKeepingPrevious frames $ \e -> do
        oneShot <- headE =<< tailE e
        collections <- forM [1 .. collectionCount] $ \i -> do
          let key = fromIntegral i
              removal = PatchIntMap (IntMap.singleton key Nothing) <$ oneShot
          members <- holdIncremental (IntMap.singleton key (fmapCheap (+ i) silent)) (leftmost [removal, fmapMaybe (const Nothing) chain])
          pure $ fmapCheap sum (mergeIntIncremental members)
        pure $ leftmost (e : collections)

    -- The patch depends on the key, so that GHC doesn't share one merge.
    emptyCollectionsPatchedEveryFrame :: TestPlan t m => Word -> Word -> m (Event t Word)
    emptyCollectionsPatchedEveryFrame collectionCount chainLength = do
      e <- events frames
      silent <- never'
      let chain = mergeChain chainLength silent
      collections <- forM [1 .. collectionCount] $ \i -> do
        let deletion = PatchIntMap (IntMap.singleton (fromIntegral i) Nothing) <$ e
        members <- holdIncremental IntMap.empty (leftmost [fmapMaybe (const Nothing) chain, deletion])
        pure $ fmapCheap sum (mergeIntIncremental members)
      pure $ leftmost (e : collections)

    collectionsEmptiedEveryOtherFrame :: TestPlan t m => Bool -> m (Event t (IntMap Word))
    collectionsEmptiedEveryOtherFrame emptiesOut = do
      e <- events frames
      silent <- plan []
      collections <- forM [1 .. n] $ \i -> do
        let alternatingMember = fmapCheap (+ i) silent
            initialMembers
              | emptiesOut = IntMap.singleton 1 alternatingMember
              | otherwise = IntMap.fromList [(1, alternatingMember), (2, fmapCheap (+ succ i) silent)]
            patches =
              fmapCheap
                ( \occurrence ->
                    PatchIntMap
                      $ IntMap.singleton 1
                      $ if even occurrence then Just alternatingMember else Nothing
                )
                e
        mergeIntIncremental <$> holdIncremental initialMembers patches
      pure $ leftmost (fmapCheap (IntMap.singleton 0) (oneDyingPerFrame e) : collections)

    frozenPullOverHolds :: TestPlan t m => Word -> m (Behavior t Word)
    frozenPullOverHolds holdCount = do
      firstOccurrence <- headE =<< events frames
      holds <- forM [1 .. holdCount] $ \i -> hold i (fmapCheap (+ i) firstOccurrence)
      pure $ pull $ sum <$> traverse sample holds

-- | n subscribed nodes that no occurrence reaches, next to constant work per
-- frame, so the time of a frame must not grow with n.
eventsDyingPerFrame :: Word -> [(String, TestCase)]
eventsDyingPerFrame n =
  [ testE "registered-switches-over-reconnecting-switch" $ do
      e <- events frames
      silentOnEvenFrames <- never'
      silentOnOddFrames <- never'
      reconnecting <-
        switch
          <$> hold silentOnEvenFrames (fmapCheap (\frame -> if even frame then silentOnEvenFrames else silentOnOddFrames) e)
      registeredSwitches <- replicateM (fromIntegral n) $ switch <$> hold never (fmapCheap (const never) reconnecting)
      pure $ leftmost (e : registeredSwitches)
  , testE "registered-switches-next-to-reconnecting-switch" $ do
      e <- events frames
      silent <- never'
      let shared = mergeChain 1 silent
      registeredSwitches <- replicateM (fromIntegral n) $ switch <$> hold never (fmapCheap (const never) shared)
      reconnecting <- switch <$> hold (fmapCheap (+ 1) shared) (fmapCheap (\frame -> fmapCheap (+ frame) shared) e)
      overReconnecting <- switch <$> hold never (fmapCheap (const never) reconnecting)
      pure $ leftmost (e : registeredSwitches <> [overReconnecting])
  , testE "registered-switches-over-switch-on-one-shot-events" $ do
      request <- plan [(frame, frame) | frame <- [1, 3 .. frames]]
      response <- plan [(frame, frame) | frame <- [2, 4 .. frames]]
      firstResponse <- switch <$> hold never (pushAlways (const $ headE response) request)
      let holdUpdate = leftmost [fmapMaybe (const Nothing) firstResponse, never]
      registeredSwitches <- replicateM (fromIntegral n) $ switch <$> hold never holdUpdate
      pure $ leftmost (firstResponse : registeredSwitches)
  , testE "switches-that-can-occur-over-switch-on-one-shot-events" $ do
      request <- plan [(frame, frame) | frame <- [1, 3 .. frames]]
      response <- plan [(frame, frame) | frame <- [2, 4 .. frames]]
      silent <- never'
      firstResponse <- switch <$> hold never (pushAlways (const $ headE response) request)
      let holdUpdate = leftmost [fmapMaybe (const Nothing) firstResponse, never]
      switchesThatCanOccur <- replicateM (fromIntegral n) $ switch <$> hold silent holdUpdate
      pure $ leftmost (firstResponse : switchesThatCanOccur)
  , testE "registered-switch-over-switch-between-long-chains" $ do
      e <- events frames
      silentOnEvenFrames <- never'
      silentOnOddFrames <- never'
      let chainOnEvenFrames = mergeChain n silentOnEvenFrames
          chainOnOddFrames = mergeChain n silentOnOddFrames
      reconnecting <-
        switch
          <$> hold chainOnEvenFrames (fmapCheap (\frame -> if even frame then chainOnEvenFrames else chainOnOddFrames) e)
      registeredSwitch <- switch <$> hold never (fmapCheap (const never) reconnecting)
      pure $ leftmost [e, registeredSwitch, chainOnEvenFrames, chainOnOddFrames]
  , testE "registered-switches-over-collection-that-loses-a-member" $ do
      e <- events frames
      silent <- never'
      let alternatingMember = fmapCheap (+ 1) silent
          patches =
            fmapCheap (\frame -> PatchIntMap $ IntMap.singleton 1 $ if even frame then Just alternatingMember else Nothing) e
      members <- holdIncremental (IntMap.fromList [(0, silent), (1, alternatingMember)]) patches
      let collection = fmapCheap sum (mergeIntIncremental members)
      registeredSwitches <- replicateM (fromIntegral n) $ switch <$> hold never (fmapCheap (const never) collection)
      pure $ leftmost (e : registeredSwitches)
  , testE "rebuilt-switch-over-long-chain" $ do
      silent <- never'
      let holdUpdate = fmapCheap (const never) (mergeChain n silent)
      switches frames $ \e -> do
        newSwitch <- switch <$> hold never holdUpdate
        pure $ leftmost [e, newSwitch]
  , testE "rebuilt-switch-over-merge-of-switches-that-wait-for-it" $ do
      silent <- never'
      rec let stateUpdate = leftmost (emptySlots <> [silent])
              holdUpdate = fmapCheap (const never) stateUpdate
          emptySlots <- replicateM (fromIntegral n) $ switch <$> hold never holdUpdate
      switches frames $ \e -> do
        newSwitch <- switch <$> hold never holdUpdate
        pure $ leftmost [e, newSwitch]
  , testE "switches-over-pull-of-constant-holds-and-a-hold-that-can-change" $ do
      firstOccurrence <- headE =<< events frames
      silent <- never'
      holdThatCanChange <- hold 0 silent
      constantHolds <- forM [1 .. n] $ \i -> hold i (fmapCheap (+ i) firstOccurrence)
      let mostlyConstantPull = pull $ (+) <$> sample holdThatCanChange <*> (sum <$> traverse sample constantHolds)
      switches frames $ \e -> do
        pullValue <- sample mostlyConstantPull
        pure $ leftmost (e : [switch (fmapCheap (+ (pullValue + i)) never <$ mostlyConstantPull) | i <- [1 .. builtPerFrame]])
  , testE "switches-over-long-chain-between-switches-dying" $ do
      silent <- never'
      let chain = fmapCheap (const never) (mergeChain n silent)
      switches frames $ \e -> do
        fired <- headE e
        pairs <- forM [1 .. builtPerFrame] $ \i -> do
          overChain <- switch <$> hold never chain
          dying <- switch <$> hold never (fmapCheap (const never) (fmapCheap (+ i) fired))
          pure [overChain, dying]
        pure $ leftmost (e : concat pairs)
  , testE "registered-switches-over-switch-reading-a-hold-becoming-constant" $ do
      request <- plan [(frame, frame) | frame <- [1, 3 .. frames]]
      response <- plan [(frame, frame) | frame <- [2, 4 .. frames]]
      silent <- never'
      holdThatCanChange <- hold 0 silent
      holdOfHoldBecomingConstant <- hold (constant (0 :: Word)) $ pushAlways (const $ hold 0 . fmapMaybe (const Nothing) =<< headE response) request
      let readingSwitch = switch $ pull $ do
            _ <- sample holdThatCanChange
            holdBecomingConstant <- sample holdOfHoldBecomingConstant
            _ <- sample holdBecomingConstant
            pure never
      registeredSwitches <- replicateM (fromIntegral n) $ switch <$> hold never (fmapCheap (const never) readingSwitch)
      pure $ leftmost (request : registeredSwitches)
  , testE "registered-switches-over-switches-with-alternating-paths" $ do
      e <- events frames
      firstSilent <- never'
      secondSilent <- never'
      firstRootHold <- hold 0 firstSilent
      secondRootHold <- hold 0 secondSilent
      firstReadsItsRoot <- hold True (fmapCheap even e)
      let switchReading readsOwnRoot otherSwitchHold ownRootHold = switch $ pull $ do
            readsRoot <- sample readsOwnRoot
            _ <- sample otherSwitchHold
            when readsRoot $ void $ sample ownRootHold
            pure never
      rec let first = switchReading firstReadsItsRoot secondHold firstRootHold
              second = switchReading (not <$> firstReadsItsRoot) firstHold secondRootHold
          firstHold <- hold (0 :: Word) (fmapCheap (const 0) first)
          secondHold <- hold (0 :: Word) (fmapCheap (const 0) second)
      registeredSwitches <- forM [1 .. n] $ \i -> forM [first, second] $ \alternating ->
        switch <$> hold never (fmapCheap (const never) (leftmost [fmapCheap (+ i) alternating, never]))
      pure $ leftmost (e : concat registeredSwitches)
  ]
  where
    frames :: Word
    frames = 10

    builtPerFrame :: Word
    builtPerFrame = 100

-- | Merges, because each merge is a node of its own, while an fmap uses the
-- node of its parent.
mergeChain :: Reflex t => Word -> Event t Word -> Event t Word
mergeChain chainLength root =
  iter (\inner -> leftmost [inner, never]) chainLength (fmapCheap (+ (1 :: Word)) root)

-- | Like 'switches', but keeps each frame's sub-network subscribed for one
-- more frame.
switchesKeepingPrevious
  :: TestPlan t m
  => Word
  -> (forall n2. (MonadHold t n2, MonadFix n2) => Event t Word -> n2 (Event t Word))
  -> m (Event t Word)
switchesKeepingPrevious numFrames f = do
  es <- events numFrames
  let built = pushAlways (\occurrence -> f (fmapCheap (+ occurrence) es)) es
  newest <- hold never built
  replaced <- hold never (tag newest built)
  pure $ leftmost [switch newest, switch replaced]

-- | A chain of minimal cycles, each a 'switch' over a 'hold' that only its own
-- cycle or the previous cycle updates.
cascadeOfCycles :: (Reflex t, MonadHold t m, MonadFix m) => Word -> Event t Word -> m (Event t Word)
cascadeOfCycles cycleCount e = do
  firstCycleInput <- headE =<< tailE e
  let nextCycle previousOutput = do
        rec currentParentHold <-
              hold never $
                leftmost
                  [ fmapCheap (const never) inner
                  , fmapCheap (const never) previousOutput
                  ]
            let inner = switch currentParentHold
        pure inner
  iterM nextCycle cycleCount firstCycleInput

-- | A ring of 'hold'-and-'switch' pairs. The first switch starts on a 'headE'
-- that has already occurred, so its root event search visits every pair.
cycleRing :: (Reflex t, MonadHold t m, MonadFix m) => Word -> Event t Word -> m (Event t Word)
cycleRing size e = do
  ringInput <- headE e
  rec firstSwitch <- fmap switch $ hold ringInput $ fmapCheap (const never) lastSwitch
      lastSwitch <-
        iterM
          (\previous -> switch <$> hold previous (fmapMaybe (const Nothing) previous))
          (size - 1)
          firstSwitch
  pure lastSwitch

giantCycles :: Word -> Word -> [(String, TestCase)]
giantCycles size frames =
  [ testE "giant-cycle" $ switches frames (cycleRing size)
  ]

dyingCascades :: Word -> Word -> [(String, TestCase)]
dyingCascades size frames =
  [ testE "dying-cascade" $ switchesKeepingPrevious frames (cascadeOfCycles size)
  ]

-- | A switch over 'never' whose behavior reads a hold through @depth@ levels of
-- pulls, each reading the previous level twice. A search that enters a read
-- set once per path takes 2^depth steps.
pullDiamonds :: Word -> Word -> [(String, TestCase)]
pullDiamonds depth frames =
  [ testE "switch-over-pull-diamond" $ switches frames $ \e -> do
      h <- hold 0 e
      let level b = (+) <$> b <*> b
          diamond = iter level depth h
      pure $ switch (never <$ diamond) `asTypeOf` e
  ]

-- | The fixed cost of a frame: one root fires into one handle.
emptyFrames :: Word -> [(String, TestCase)]
emptyFrames frames =
  [ testE "empty-frame" $ events frames
  ]
