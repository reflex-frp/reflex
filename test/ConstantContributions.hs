{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Tests that collecting contributions doesn't keep the ones that can't change
-- any more.
module Main (main) where

import Control.Applicative ((<|>))
import Control.Exception (evaluate)
import Control.Monad (join, replicateM_)
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Primitive (touch)
import Data.Dependent.Sum (DSum ((:=>)))
import Data.Functor.Identity (Identity (..))
import qualified Data.IntMap.Strict as IntMap
import Data.Monoid (Sum (..))
import Data.Void (absurd)
import GHC.Stats (gc, gcdetails_live_bytes, getRTSStats)
import System.Mem (performMajorGC)
import Test.Tasty (TestName, TestTree, defaultMain, testGroup)
import Test.Tasty.ExpectedFailure (expectFailBecause)
import Test.Tasty.HUnit (assertBool, testCase, testCaseInfo, (@?=))
import Text.Printf (printf)

import Reflex
import Reflex.Host.Class
import Reflex.Spider.Internal (HasSpiderTimeline)
import qualified Reflex.Spider.Internal as S
import Test.Collect (collectAndSettle)

main :: IO ()
main =
  defaultMain $
    testGroup
      "ConstantContributions"
      [ liveHeapGrowthCase "holds that nothing keeps" holdsThatNothingKeeps
      , liveHeapGrowthCase "events that have died in an incremental merge" deadEventsInAnIncrementalMerge
      , expectFailBecause "nothing removes a constant Dynamic from the Incremental" $
          liveHeapGrowthCase "constant Dynamics in an incremental merge" constantDynamicsInAnIncrementalMerge
      , chainOfPullsIsConstant
      , expectFailBecause "a constant pull keeps its compute function and the behaviors that it read"
          $ liveHeapGrowthCase "a chain of pulls over constant holds"
          $ addOneContributionToChainOfPulls <$> chainOfPullsOverConstantHolds
      , expectFailBecause "the hold keeps the merges that have died in its value" $
          liveHeapGrowthCase "merges that have died in the value of a hold" deadMergesInTheValueOfAHold
      , liveHeapGrowthCase "events that have died that EventWriterT's keyed traversal collects" deadEventsInEventWriterT
      , expectFailBecause "nothing removes a child from the keyed traversal" $
          liveHeapGrowthCase "constant Dynamics that DynamicWriterT's keyed traversal collects" constantDynamicsInDynamicWriterT
      ]

contributionsAtFirstMeasurement :: Int
contributionsAtFirstMeasurement = 2000

contributionsAtLastMeasurement :: Int
contributionsAtLastMeasurement = 20000

allowedLiveHeapGrowthPerContribution :: Integer
allowedLiveHeapGrowthPerContribution = 32

liveHeapGrowthCase :: TestName -> (forall x. HasSpiderTimeline x => SpiderHost x (SpiderHost x ())) -> TestTree
liveHeapGrowthCase name setUpAddOneContribution = testCaseInfo name $ do
  (liveBytesAtFirstMeasurement, liveBytesAtLastMeasurement) <-
    withSpiderTimeline $ runSpiderHostForTimeline $ do
      addOneContribution <- setUpAddOneContribution
      replicateM_ contributionsAtFirstMeasurement addOneContribution
      liveBytesAtFirst <- liveBytesAfterRetirements
      replicateM_ (contributionsAtLastMeasurement - contributionsAtFirstMeasurement) addOneContribution
      liveBytesAtLast <- liveBytesAfterRetirements
      liftIO $ touch addOneContribution
      pure (liveBytesAtFirst, liveBytesAtLast)
  let growthPerContribution =
        (liveBytesAtLastMeasurement - liveBytesAtFirstMeasurement)
          `div` fromIntegral (contributionsAtLastMeasurement - contributionsAtFirstMeasurement)
      description =
        printf
          "%d live bytes after %d contributions, %d after %d: %d bytes per contribution"
          liveBytesAtFirstMeasurement
          contributionsAtFirstMeasurement
          liveBytesAtLastMeasurement
          contributionsAtLastMeasurement
          growthPerContribution
  assertBool description $ growthPerContribution <= allowedLiveHeapGrowthPerContribution
  pure description

liveBytesAfterRetirements :: HasSpiderTimeline x => SpiderHost x Integer
liveBytesAfterRetirements = do
  runHostFrame $ pure ()
  liftIO $ do
    collectAndSettle
    performMajorGC
    fromIntegral . gcdetails_live_bytes . gc <$> getRTSStats

data RetirableRoot x a = RetirableRoot
  { rootEvent :: Event (SpiderTimeline x) a
  , rootTrigger :: EventTrigger (SpiderTimeline x) a
  , retireRoot :: IO ()
  }

newRetirableRoot :: HasSpiderTimeline x => SpiderHost x (RetirableRoot x a)
newRetirableRoot = do
  (event, trigger, retire) <- newEventWithTrigger
  pure
    RetirableRoot
      { rootEvent = event
      , rootTrigger = trigger
      , retireRoot = retire
      }

insertionsUnderNewKeys :: (Reflex t, MonadHold t m, MonadFix m) => Event t v -> m (Event t (PatchIntMap v))
insertionsUnderNewKeys values = do
  numberedValues <- numberOccurrencesFrom 0 values
  pure $ ffor numberedValues $ \(key, value) -> PatchIntMap $ IntMap.singleton key (Just value)

-- | Checks that the sum occurs with 1 when the new contribution occurs.
addOneEventContribution
  :: HasSpiderTimeline x
  => ([DSum (EventTrigger (SpiderTimeline x)) Identity] -> SpiderHost x (Maybe Int))
  -> EventTrigger (SpiderTimeline x) (Event (SpiderTimeline x) Int)
  -> SpiderHost x ()
addOneEventContribution fireAndReadSum newContributionTrigger = do
  input <- newRetirableRoot
  _ <- fireAndReadSum [newContributionTrigger :=> Identity (rootEvent input)]
  sumOccurrence <- fireAndReadSum [rootTrigger input :=> Identity 1]
  liftIO $ sumOccurrence @?= Just 1
  liftIO $ retireRoot input

holdsThatNothingKeeps :: HasSpiderTimeline x => SpiderHost x (SpiderHost x ())
holdsThatNothingKeeps = pure $ do
  input <- newRetirableRoot
  contribution <- runHostFrame $ hold (0 :: Int) (rootEvent input)
  _ <- fireEventsAndRead [rootTrigger input :=> Identity 1] (sample contribution) >>= liftIO . evaluate
  liftIO $ retireRoot input

deadEventsInAnIncrementalMerge :: HasSpiderTimeline x => SpiderHost x (SpiderHost x ())
deadEventsInAnIncrementalMerge = do
  newContribution <- newRetirableRoot
  sumOfContributions <- runHostFrame $ do
    contributionsByKey <- holdIncremental IntMap.empty =<< insertionsUnderNewKeys (rootEvent newContribution)
    pure $ sum <$> mergeIntIncremental contributionsByKey
  sumOccurrences <- runHostFrame $ subscribeEvent sumOfContributions
  let newContributionTrigger = rootTrigger newContribution
  pure $
    addOneEventContribution
      (\triggers -> fireEventsAndRead triggers $ readEvent sumOccurrences)
      newContributionTrigger

constantDynamicsInAnIncrementalMerge :: HasSpiderTimeline x => SpiderHost x (SpiderHost x ())
constantDynamicsInAnIncrementalMerge = do
  newContribution <- newRetirableRoot
  sumOfContributions <- runHostFrame $ do
    contributionsByKey <- holdIncremental IntMap.empty =<< insertionsUnderNewKeys (rootEvent newContribution)
    pure $ fmap (sum . IntMap.elems) $ incrementalToDynamic $ mergeIntDynIncremental contributionsByKey
  sumUpdates <- runHostFrame $ subscribeEvent $ updated sumOfContributions
  let newContributionTrigger = rootTrigger newContribution
  let fireAndReadSum triggers = fireEventsAndRead triggers $ do
        _ <- readEvent sumUpdates
        sample $ current sumOfContributions
  pure $ do
    input <- newRetirableRoot
    contribution <- runHostFrame $ holdDyn (0 :: Int) (rootEvent input)
    _ <- fireAndReadSum [newContributionTrigger :=> Identity contribution] >>= liftIO . evaluate
    _ <- fireAndReadSum [rootTrigger input :=> Identity 1] >>= liftIO . evaluate
    liftIO $ retireRoot input

-- | A copy of the merge in "Reflex.DynamicWriter.Base", which doesn't export it.
mergeIntDynIncremental :: Reflex t => Incremental t (PatchIntMap (Dynamic t v)) -> Incremental t (PatchIntMap v)
mergeIntDynIncremental a = unsafeBuildIncremental (mapM (sample . current) =<< sample (currentIncremental a)) $ addedAndRemovedValues <> changedValues
  where
    changedValues = fmap (PatchIntMap . fmap Just) $ mergeIntIncremental $ unsafeMapIncremental (fmap updated) (fmap updated) a
    addedAndRemovedValues = flip pushAlways (updatedIncremental a) $ \(PatchIntMap m) -> PatchIntMap <$> mapM (mapM (sample . current)) m

data ChainOfPulls x = ChainOfPulls
  { addOneContributionToChainOfPulls :: SpiderHost x ()
  , sumOfChainOfPulls :: Behavior (SpiderTimeline x) Int
  , retireNewContribution :: IO ()
  }

chainOfPullsOverConstantHolds :: HasSpiderTimeline x => SpiderHost x (ChainOfPulls x)
chainOfPullsOverConstantHolds = do
  newContribution <- newRetirableRoot
  sumOfAllContributions <-
    runHostFrame $
      accumB (\sumOfEarlier contribution -> (+) <$> sumOfEarlier <*> contribution) (constant 0) (rootEvent newContribution)
  let sumOfContributions = join sumOfAllContributions
  let newContributionTrigger = rootTrigger newContribution
  pure
    ChainOfPulls
      { addOneContributionToChainOfPulls = do
          input <- newRetirableRoot
          contribution <- runHostFrame $ hold 0 (rootEvent input)
          _ <- fireEventsAndRead [newContributionTrigger :=> Identity contribution] (sample sumOfContributions) >>= liftIO . evaluate
          _ <- fireEventsAndRead [rootTrigger input :=> Identity 1] (sample sumOfContributions) >>= liftIO . evaluate
          liftIO $ retireRoot input
      , sumOfChainOfPulls = sumOfContributions
      , retireNewContribution = retireRoot newContribution
      }

-- | Shows that the pulls that the chain-of-pulls case keeps can't change any more.
chainOfPullsIsConstant :: TestTree
chainOfPullsIsConstant = testCase "a chain of pulls over constant holds is constant" $ do
  sumAndIsConstant <- withSpiderTimeline $ runSpiderHostForTimeline $ do
    chain <- chainOfPullsOverConstantHolds
    replicateM_ 10 $ addOneContributionToChainOfPulls chain
    liftIO $ retireNewContribution chain
    runHostFrame $ pure ()
    runHostFrame $ S.SpiderHostFrame $ S.sampleIsConstant $ S.unSpiderBehavior $ sumOfChainOfPulls chain
  sumAndIsConstant @?= (10, True)

deadMergesInTheValueOfAHold :: HasSpiderTimeline x => SpiderHost x (SpiderHost x ())
deadMergesInTheValueOfAHold = do
  newContribution <- newRetirableRoot
  mergeOfAllContributions <-
    runHostFrame $
      accumB (\mergeOfEarlier contribution -> mergeWith (+) [mergeOfEarlier, contribution]) never (rootEvent newContribution)
  sumOccurrences <- runHostFrame $ subscribeEvent $ switch mergeOfAllContributions
  let newContributionTrigger = rootTrigger newContribution
  pure $
    addOneEventContribution
      (\triggers -> fireEventsAndRead triggers $ readEvent sumOccurrences)
      newContributionTrigger

deadEventsInEventWriterT :: HasSpiderTimeline x => SpiderHost x (SpiderHost x ())
deadEventsInEventWriterT = do
  newContribution <- newRetirableRoot
  (told, fireCommand) <- hostPerformEventT $ do
    insertions <- insertionsUnderNewKeys $ rootEvent newContribution
    snd <$> runEventWriterT (traverseIntMapWithKeyWithAdjust (\_ input -> tellEvent $ Sum <$> input) IntMap.empty insertions)
  toldOccurrences <- runHostFrame $ subscribeEvent told
  let newContributionTrigger = rootTrigger newContribution
  let fireAndReadSum triggers =
        either absurd (fmap getSum)
          <$> runFireCommandAndRead fireCommand triggers Nothing (\earlier -> Right . (earlier <|>) <$> readEvent toldOccurrences)
  pure $ addOneEventContribution fireAndReadSum newContributionTrigger

constantDynamicsInDynamicWriterT :: HasSpiderTimeline x => SpiderHost x (SpiderHost x ())
constantDynamicsInDynamicWriterT = do
  newContribution <- newRetirableRoot
  (written, fireCommand) <- hostPerformEventT $ do
    insertions <- insertionsUnderNewKeys $ rootEvent newContribution
    snd <$> runDynamicWriterT (traverseIntMapWithKeyWithAdjust (\_ input -> tellDyn =<< holdDyn (Sum 0) (Sum <$> input)) IntMap.empty insertions)
  writtenUpdates <- runHostFrame $ subscribeEvent $ updated written
  let newContributionTrigger = rootTrigger newContribution
  let fireAndReadSum triggers =
        either absurd getSum
          <$> runFireCommandAndRead fireCommand triggers (Sum (0 :: Int)) (\_ -> readEvent writtenUpdates >> Right <$> sample (current written))
  pure $ do
    input <- newRetirableRoot
    _ <- fireAndReadSum [newContributionTrigger :=> Identity (rootEvent input)] >>= liftIO . evaluate
    _ <- fireAndReadSum [rootTrigger input :=> Identity 1] >>= liftIO . evaluate
    liftIO $ retireRoot input
