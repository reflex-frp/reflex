{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -fno-full-laziness -fno-cse #-}

-- | Test suite for event death.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM, when, (>=>))
import Control.Monad.IO.Class (liftIO)
import Data.Dependent.Map (DMap)
import qualified Data.Dependent.Map as DMap
import Data.Dependent.Sum (DSum (..), (==>))
import Data.Functor.Identity (Identity (..))
import Data.Functor.Misc (ComposeMaybe (..), Const2 (..))
import Data.IORef
import qualified Data.IntMap as IntMap
import qualified Data.Map as Map
import Data.Maybe (isNothing)
import Data.Tuple (swap)
import Test.Tasty (TestTree, defaultMain, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit

import Reflex
import Reflex.Host.Class
import qualified Reflex.Spider.Internal as S
import Test.Collect (collectAndSettle)

type T = SpiderTimeline Global

main :: IO ()
main =
  defaultMain
    $ localOption (mkTimeout 10000000)
    $ testGroup
      "DeadEvents"
      [ everyCombinator
      , mergeCases
      , changeEventOverTheParentOfAMerge
      , mergeUnsubscribedBeforeItsReachabilityCheck
      , mergeUnsubscribedAfterItsChangeEventFired
      , switchCases
      , holdCases
      , cycleCases
      , reachabilityTreePathCases
      , canStillOccurAfterParentDiesCases
      , retiredInputDoesntFire
      , rootRetiredMoreThanOnce
      , retiredKeyedRoot
      ]

lastFrame :: Int
lastFrame = 3

data Death
  = DeadAtBuild
  | DiesAfterFrame Int
  | CanStillOccurAfterTheLastFrame
  deriving (Eq, Show)

data GarbageCollectorMode
  = WithoutExplicitGarbageCollection
  | GarbageCollectBeforeEachCheck
  deriving (Eq, Show)

data TestEventInput = TestEventInput
  { inputFirings :: [(Int, Int)]
  , inputRetiredAfter :: Maybe Int
  }

inputThatCanOccur, idleInput, retiredInput, retiredIdleInput :: TestEventInput
inputThatCanOccur = TestEventInput [(1, 1), (2, 2), (3, 3)] Nothing
idleInput = TestEventInput [] Nothing
retiredInput = TestEventInput [(1, 1)] (Just 1)
retiredIdleInput = TestEventInput [] (Just 1)

data Case = Case
  { caseName :: String
  , caseInput :: Maybe TestEventInput
  -- ^ 'Nothing' = 'never'
  , caseBuild :: Event T Int -> HostFrame T (Event T Int)
  , caseOccurrences :: [(Int, Int)]
  , caseDeath :: Death
  }

runFrames
  :: GarbageCollectorMode
  -> Maybe TestEventInput
  -> (Event T Int -> HostFrame T a)
  -> (a -> ReadPhase (SpiderHost Global) frameRead)
  -> (a -> SpiderHost Global checkResult)
  -> SpiderHost Global (a, [(Int, frameRead)], [(Int, checkResult)])
runFrames mode maybeInput build readIn checkAfter = do
  (triggerEvent, trigger, retire) <- newEventWithTrigger
  let (inputEvent, firings, retiredAfter) = case maybeInput of
        Nothing -> (never, [], Nothing)
        Just input -> (triggerEvent, inputFirings input, inputRetiredAfter input)
      afterFrame built frame = do
        when (mode == GarbageCollectBeforeEachCheck) $ liftIO collectAndSettle
        checked <- checkAfter built
        when (retiredAfter == Just frame) $ liftIO retire
        pure checked
  (built, read0) <- hostFrameAndRead $ do
    built <- build inputEvent
    pure ([], (,) built <$> readIn built)
  check0 <- afterFrame built 0
  (frameReads, checks) <- fmap unzip $ forM [1 .. lastFrame] $ \frame -> do
    frameRead <-
      fireEventsAndRead
        [trigger ==> value | (firingFrame, value) <- firings, firingFrame == frame]
        (readIn built)
    (,) frameRead <$> afterFrame built frame
  pure (built, zip [0 ..] (read0 : frameReads), zip [0 ..] (check0 : checks))

caseTree :: Case -> TestTree
caseTree testCaseSpec =
  testGroup
    (caseName testCaseSpec)
    [ testCase (show mode) $ do
        onEndRunCount <- newIORef (0 :: Int)
        let takeOnEndRuns = atomicModifyIORef' onEndRunCount (0,)
        ((e, handle), frameReads, runsPerFrame) <-
          runSpiderHost $
            runFrames
              mode
              (caseInput testCaseSpec)
              ( \input -> do
                  e <- caseBuild testCaseSpec input
                  handle <- subscribeEventUntilEnd (modifyIORef' onEndRunCount succ) e
                  pure (e, handle)
              )
              (maybe (pure Nothing) readEvent . snd)
              (\_ -> liftIO takeOnEndRuns)
        hasDiedAfterTheLastFrame <- runSpiderHost $ isNothing <$> runHostFrame (subscribeEventUntilEnd (pure ()) e)
        onEndRunsAfterTheLastFrame <- takeOnEndRuns
        assertEqual "Occurrences" (caseOccurrences testCaseSpec) [(frame, value) | (frame, Just value) <- frameReads]
        assertEqual "Died at build time" (caseDeath testCaseSpec == DeadAtBuild) (isNothing handle)
        assertEqual
          "Died in an unexpected frame"
          [frame | DiesAfterFrame frame <- [caseDeath testCaseSpec]]
          (concat [replicate runs frame | (frame, runs) <- runsPerFrame <> [(lastFrame + 1, onEndRunsAfterTheLastFrame)]])
        assertEqual "Died after the last frame" (caseDeath testCaseSpec /= CanStillOccurAfterTheLastFrame) hasDiedAfterTheLastFrame
    | mode <- [WithoutExplicitGarbageCollection, GarbageCollectBeforeEachCheck]
    ]

baseCases :: [Case]
baseCases =
  [ Case "over never" Nothing pure [] DeadAtBuild
  , Case "over now" Nothing (\_ -> fmapCheap (const 0) <$> now) [(0, 0)] (DiesAfterFrame 0)
  , Case "over an input that can occur" (Just inputThatCanOccur) pure [(1, 1), (2, 2), (3, 3)] CanStillOccurAfterTheLastFrame
  , Case "over a headE" (Just inputThatCanOccur) headE [(1, 1)] (DiesAfterFrame 1)
  , Case "over a retired input" (Just retiredInput) pure [(1, 1)] (DiesAfterFrame 2)
  , Case "over an input retired before it fired" (Just retiredIdleInput) pure [] (DiesAfterFrame 2)
  ]

everyCombinator :: TestTree
everyCombinator =
  testGroup "every combinator over every base event" $
    let combinator :: String -> (Event T Int -> HostFrame T (Event T Int)) -> (Case -> Case) -> TestTree
        combinator name build expect =
          testGroup
            name
            [caseTree $ expect baseCase {caseBuild = caseBuild baseCase >=> build} | baseCase <- baseCases]
        combinatorWithBaseExpectation name build = combinator name build id
        combinatorWithDeferredInit name build = combinator name build diesAfterBuildFrame
        -- A hold or a merge subscribes in a deferred init, so an event that has
        -- died at build dies at the end of the build frame.
        diesAfterBuildFrame :: Case -> Case
        diesAfterBuildFrame testCaseSpec = case caseDeath testCaseSpec of
          DeadAtBuild -> testCaseSpec {caseDeath = DiesAfterFrame 0}
          _ -> testCaseSpec
        firstOccurrenceDoubled :: [(Int, Int)] -> [(Int, Int)]
        firstOccurrenceDoubled ((frame, value) : rest) = (frame, 2 * value) : rest
        firstOccurrenceDoubled [] = []
        firstOccurrenceOnly :: Case -> Case
        firstOccurrenceOnly testCaseSpec = case caseOccurrences testCaseSpec of
          [] -> testCaseSpec
          first@(frame, _) : _ -> testCaseSpec {caseOccurrences = [first], caseDeath = DiesAfterFrame frame}
        withOccurrences :: ([(Int, Int)] -> [(Int, Int)]) -> Case -> Case
        withOccurrences change testCaseSpec = testCaseSpec {caseOccurrences = change (caseOccurrences testCaseSpec)}
        passesThrough :: (Int -> Int) -> Case -> Case
        passesThrough f = withOccurrences (map (fmap f))
    in [ combinatorWithBaseExpectation "the base event itself" pure
       , combinator "push" (\e -> pure $ push (pure . Just . (+ 1)) e) (passesThrough (+ 1))
       , combinator "pushCheap" (\e -> pure $ pushCheap (pure . Just . (+ 1)) e) (passesThrough (+ 1))
       , combinatorWithBaseExpectation "fan" (\e -> pure $ select (fanMap (fmapCheap (Map.singleton (0 :: Int)) e)) (Const2 0))
       , combinatorWithBaseExpectation "fanInt" (\e -> pure $ selectInt (fanInt (fmapCheap (IntMap.singleton 0) e)) 0)
       , combinatorWithDeferredInit "merge" (\e -> pure $ fmapCheap sum $ mergeMap $ Map.singleton (0 :: Int) e)
       , combinatorWithDeferredInit
           "merge with a sibling that is never"
           (\e -> pure $ fmapCheap sum $ mergeMap $ Map.fromList [(0 :: Int, e), (1, never)])
       , combinatorWithDeferredInit "mergeInt" (\e -> pure $ fmapCheap sum $ mergeInt $ IntMap.singleton 0 e)
       , combinatorWithDeferredInit "mergeInt with a sibling that is never" (\e -> pure $ mergeWith (+) [e, never])
       , combinator
           "mergeInt with a sibling that dies at the first occurrence"
           ( \e -> do
               firstOne <- headE e
               pure $ mergeWith (+) [firstOne, e]
           )
           (diesAfterBuildFrame . withOccurrences firstOccurrenceDoubled)
       , combinator
           "merge with a sibling that dies at the first occurrence"
           ( \e -> do
               firstOne <- headE e
               pure $ fmapCheap sum $ mergeMap $ Map.fromList [(0 :: Int, firstOne), (1, e)]
           )
           (diesAfterBuildFrame . withOccurrences firstOccurrenceDoubled)
       , combinatorWithBaseExpectation "coincidence" (\e -> pure $ coincidence $ fmapCheap (<$ e) e)
       , combinatorWithBaseExpectation "switch over a constant behavior" (\e -> pure $ switch $ constant e)
       , combinatorWithDeferredInit "switch over a hold that never changes" (\e -> switch <$> hold e never)
       , combinator "headE" headE firstOccurrenceOnly
       , combinatorWithBaseExpectation "the updates of a hold" (fmap updated . holdDyn 0)
       , combinatorWithDeferredInit "switchHoldPromptly onto the base event" (\e -> switchHoldPromptly never (e <$ e))
       ]

mergeCases :: TestTree
mergeCases =
  testGroup "a merge whose parent set changes" $
    let casesForMergeType
          :: String
          -> (IntMap.IntMap (Event T Int) -> Event T (PatchIntMap (Event T Int)) -> HostFrame T (Event T Int))
          -> TestTree
        casesForMergeType name collection =
          testGroup
            ("merge of " <> name)
            [ caseTree $
                Case
                  "patched from never to an event that can occur"
                  (Just inputThatCanOccur)
                  ( \e -> collection (IntMap.singleton 0 never) $ ffor e $ \v ->
                      PatchIntMap $ IntMap.singleton 0 $ Just $ if v == 1 then never else e
                  )
                  [(3, 3)]
                  CanStillOccurAfterTheLastFrame
            , caseTree $
                Case
                  "patched from now to an event that can occur keeps that parent"
                  (Just inputThatCanOccur)
                  ( \e -> do
                      buildTime <- now
                      collection (IntMap.singleton 0 (1 <$ buildTime)) $ PatchIntMap (IntMap.singleton 0 (Just e)) <$ buildTime
                  )
                  [(0, 1), (1, 1), (2, 2), (3, 3)]
                  CanStillOccurAfterTheLastFrame
            , caseTree $
                Case
                  "change event dies, leaving merge parents empty"
                  (Just inputThatCanOccur)
                  ( \e -> do
                      firstOne <- headE e
                      collection (IntMap.singleton 0 never) (PatchIntMap (IntMap.singleton 0 Nothing) <$ firstOne)
                  )
                  []
                  (DiesAfterFrame 1)
            , caseTree $
                Case
                  "change event dies, parents that can occur remain"
                  (Just inputThatCanOccur)
                  ( \e -> do
                      firstOne <- headE e
                      collection (IntMap.singleton 0 e) (PatchIntMap IntMap.empty <$ firstOne)
                  )
                  [(1, 1), (2, 2), (3, 3)]
                  CanStillOccurAfterTheLastFrame
            , caseTree $
                Case
                  "a patch removes its last parent that can occur as its change event dies"
                  (Just inputThatCanOccur)
                  ( \e -> do
                      firstOne <- headE e
                      collection (IntMap.singleton 0 e) (PatchIntMap (IntMap.singleton 0 Nothing) <$ firstOne)
                  )
                  [(1, 1)]
                  (DiesAfterFrame 1)
            , caseTree $
                Case
                  "whose last parent and change event die in one frame"
                  (Just retiredInput)
                  (\e -> collection (IntMap.singleton 0 e) (PatchIntMap IntMap.empty <$ e))
                  [(1, 1)]
                  (DiesAfterFrame 2)
            , caseTree $
                Case
                  "patched empty by a change event that can still fire"
                  (Just inputThatCanOccur)
                  (\e -> collection (IntMap.singleton 0 e) (PatchIntMap (IntMap.singleton 0 Nothing) <$ e))
                  [(1, 1)]
                  CanStillOccurAfterTheLastFrame
            ]
        toDMap :: IntMap.IntMap (f Int) -> DMap (Const2 Int Int) f
        toDMap m = DMap.fromList [Const2 key :=> value | (key, value) <- IntMap.toList m]
    in [ casesForMergeType
           "IntMap"
           (\initial patches -> fmapCheap sum . mergeIntIncremental <$> holdIncremental initial patches)
       , casesForMergeType
           "DMap"
           ( \initial patches ->
               fmapCheap (\m -> sum [value | (Const2 _ :=> Identity value) <- DMap.toList m]) . mergeIncremental
                 <$> holdIncremental (toDMap initial) (fmapCheap (PatchDMap . toDMap . fmap ComposeMaybe . unPatchIntMap) patches)
           )
       ]

-- | The reachability check must not unsubscribe the change event while the
-- retirement notifies the input's subscribers. DEBUG_FRAME detects that.
changeEventOverTheParentOfAMerge :: TestTree
changeEventOverTheParentOfAMerge =
  testGroup
    "a merge whose change event depends on its only parent, after a garbage collection"
    [ testCase name $ do
        onEndRuns <- newIORef (0 :: Int)
        runSpiderHost $ do
          (input, _, retire) <- newEventWithTrigger
          handle <- runHostFrame $ do
            members <- holdIncremental (IntMap.singleton 0 input) (PatchIntMap IntMap.empty <$ changeOver input)
            subscribeEventUntilEnd (modifyIORef' onEndRuns succ) (mergeIntIncremental members)
          liftIO collectAndSettle
          liftIO retire
          runHostFrame (pure ())
          _ <- liftIO $ evaluate handle
          pure ()
        readIORef onEndRuns >>= (@?= 1)
    | (name, changeOver) <-
        [ ("over a push of the parent", fmap (+ 1))
        , ("over a merge of the parent", \e -> leftmost [e])
        , ("over a switch to the parent", switch . constant)
        ]
          :: [(String, Event T Int -> Event T Int)]
    ]

-- | The unsubscribed merge must not die, because its subscriber belongs to a
-- released record of the cached merge.
mergeUnsubscribedBeforeItsReachabilityCheck :: TestTree
mergeUnsubscribedBeforeItsReachabilityCheck =
  testCase "a merge that a coincidence unsubscribes before its reachability check at the end of the frame" $ do
    occurrence <- runSpiderHost $ do
      (outer, outerTrigger) <- newEventAndTrigger
      handle <- runHostFrame $ do
        members <- holdIncremental (IntMap.empty :: IntMap.IntMap (Event T Int)) never
        subscribeEvent $ coincidence $ mergeIntIncremental members <$ (outer :: Event T ())
      fireEventsAndRead [outerTrigger ==> ()] $ readEvent handle
    occurrence @?= Nothing

-- | The unsubscribed merge must not change its height, because its subscriber
-- belongs to a released record of the cached merge.
mergeUnsubscribedAfterItsChangeEventFired :: TestTree
mergeUnsubscribedAfterItsChangeEventFired =
  testCase "a merge that a headE unsubscribes after its change event fired in the same frame" $ do
    occurrence <- runSpiderHost $ do
      (input, inputTrigger) <- newEventAndTrigger
      handle <- runHostFrame $ do
        members <- holdIncremental (IntMap.empty :: IntMap.IntMap (Event T Int)) (PatchIntMap (IntMap.singleton 0 Nothing) <$ input)
        firstOccurrence <- headE $ leftmost [input, sum <$> mergeIntIncremental members]
        subscribeEvent firstOccurrence
      fireEventsAndRead [inputTrigger ==> 1] $ readEvent handle
    occurrence @?= Just 1

switchCases :: TestTree
switchCases =
  testGroup
    "a switch whose behavior changes"
    [ caseTree $
        Case
          "whose behavior becomes constant after the first occurrence"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              switch <$> hold firstOne (never <$ firstOne)
          )
          [(1, 1)]
          (DiesAfterFrame 1)
    , caseTree $
        Case
          "whose behavior can still change"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              switch <$> hold firstOne (e <$ e)
          )
          [(1, 1), (2, 2), (3, 3)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "onto an event that is never and back to one that can occur"
          (Just inputThatCanOccur)
          (\e -> switch <$> hold never (ffor e $ \v -> if v == 1 then never else e))
          [(3, 3)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "a prompt switch to a headE in the frame of its first occurrence delivers that occurrence"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              switchHoldPromptly never (firstOne <$ e)
          )
          [(1, 1)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "a switch to a headE from the frame after its first occurrence delivers nothing"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              switchHold never (firstOne <$ e)
          )
          []
          CanStillOccurAfterTheLastFrame
    ]

reachabilityTreePathCases :: TestTree
reachabilityTreePathCases =
  testGroup
    "a reachability tree path"
    [ caseTree $
        Case
          "that a switch of a later frame joins dies with its root event"
          (Just retiredInput)
          ( \e -> do
              let overInput = leftmost [fmapMaybe (const Nothing) e, never]
                  switchOnNever :: MonadHold T m => m (Event T Int)
                  switchOnNever = switch <$> hold never overInput
              builtInFrame0 <- switchOnNever
              builtInFrame1 <- switchHold never (pushAlways (const switchOnNever) e)
              pure $ leftmost [builtInFrame0, builtInFrame1]
          )
          []
          (DiesAfterFrame 2)
    , caseTree $
        Case
          "through a switch that reconnects to an event that can occur stays in the reachability forest"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              reconnecting <- switch <$> hold e (fmapCheap (+ 10) e <$ firstOne)
              switch <$> hold never (fmapMaybe (\v -> if v == 12 then Just e else Nothing) reconnecting)
          )
          [(3, 3)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "through a switch that reconnects to a node before it on the path has died"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              rec reconnectingHold <- hold e (waiting <$ firstOne)
                  let reconnecting = switch reconnectingHold
                  waiting <- switch <$> hold never (leftmost [fmapMaybe (const Nothing) reconnecting, never])
              pure waiting
          )
          []
          (DiesAfterFrame 1)
    , caseTree $
        Case
          "through a switch that reconnects to a longer path stays in the reachability forest"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              let overMerge inner = leftmost [inner, never]
                  overMerges = overMerge $ overMerge $ overMerge e
              reconnecting <- switch <$> hold (fmapCheap (+ 10) e) (overMerges <$ firstOne)
              switch <$> hold never (fmapMaybe (\v -> if v == 2 then Just e else Nothing) reconnecting)
          )
          [(3, 3)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "through a switch that reconnects to a longer path and then to a node before it on the path has died"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              secondOne <- headE (ffilter (== 2) e)
              let overMerge inner = leftmost [inner, never]
                  overMerges = overMerge $ overMerge $ overMerge e
              rec reconnectingHold <- hold e (leftmost [overMerges <$ firstOne, waiting <$ secondOne])
                  let reconnecting = switch reconnectingHold
                  waiting <- switch <$> hold never (leftmost [fmapMaybe (const Nothing) reconnecting, never])
              pure waiting
          )
          []
          (DiesAfterFrame 2)
    , caseTree $
        Case
          "through a switch whose current parent dies stays in the reachability forest"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              reconnecting <- switch <$> hold firstOne (e <$ ffilter (== 3) e)
              switch <$> hold never (fmapMaybe (const Nothing) reconnecting)
          )
          []
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "through a merge whose first parent dies stays in the reachability forest"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              let merged = leftmost [firstOne, fmapCheap (* 10) e]
              switch <$> hold never (fmapMaybe (\v -> if v == 20 then Just e else Nothing) merged)
          )
          [(3, 3)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "through a merge whose first parent is a chain of merges that dies stays in the reachability forest"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              let overMerge inner = leftmost [inner, never]
                  merged = leftmost [overMerge $ overMerge $ overMerge firstOne, fmapCheap (* 10) e]
              switch <$> hold never (fmapMaybe (\v -> if v == 20 then Just e else Nothing) merged)
          )
          [(3, 3)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "through a merge with another parent and a switch that reconnects into a cycle that has died stays in the reachability forest"
          (Just inputThatCanOccur)
          ( \e -> do
              firstOne <- headE e
              rec reconnectingHold <- hold e (waiting <$ firstOne)
                  let reconnecting = switch reconnectingHold
                  waiting <- switch <$> hold never (leftmost [fmapMaybe (const Nothing) reconnecting, never])
              let switchesToInput = fmapMaybe (\v -> if v == 20 then Just e else Nothing) (fmapCheap (* 10) e)
              switch <$> hold never (leftmost [fmapMaybe (const Nothing) reconnecting, switchesToInput])
          )
          [(3, 3)]
          CanStillOccurAfterTheLastFrame
    , caseTree $
        Case
          "through a collection that loses a member stays in the reachability forest"
          (Just inputThatCanOccur)
          ( \e -> do
              removal <- headE (PatchIntMap (IntMap.singleton 0 Nothing) <$ e)
              members <- holdIncremental (IntMap.fromList [(0, e), (1, fmapCheap (* 10) e)]) removal
              let collection = fmapCheap sum (mergeIntIncremental members)
              switch <$> hold never (fmapMaybe (\v -> if v == 20 then Just e else Nothing) collection)
          )
          [(3, 3)]
          CanStillOccurAfterTheLastFrame
    ]

-- | Each case merges the node with an event that occurs in the same frame, so
-- a height that is too low makes the merge occur twice.
canStillOccurAfterParentDiesCases :: TestTree
canStillOccurAfterParentDiesCases =
  testGroup "a node that can still occur when a parent dies" $
    let overMerge inner = leftmost [inner, never]
        overMerges :: Int -> Event T Int -> Event T Int
        overMerges mergeCount e = foldr (const overMerge) e (replicate mergeCount ())
    in [ caseTree $
           Case
             "a switch that reconnects to a higher current parent"
             (Just inputThatCanOccur)
             ( \e -> do
                 firstOne <- headE e
                 switched <- switch <$> hold firstOne (overMerges 3 e <$ ffilter (== 2) e)
                 pure $ mergeWith (+) [switched, e]
             )
             [(1, 2), (2, 2), (3, 6)]
             CanStillOccurAfterTheLastFrame
       , caseTree $
           Case
             "a switch that reconnects to a lower current parent"
             (Just inputThatCanOccur)
             ( \e -> do
                 firstOne <- headE (overMerges 3 e)
                 switched <- switch <$> hold firstOne (e <$ ffilter (== 2) e)
                 pure $ mergeWith (+) [switched, overMerges 3 e]
             )
             [(1, 2), (2, 2), (3, 6)]
             CanStillOccurAfterTheLastFrame
       , caseTree $
           Case
             "a merge whose highest parent dies and that a patch gives a higher parent"
             (Just inputThatCanOccur)
             ( \e -> do
                 firstOne <- headE (overMerges 3 e)
                 members <-
                   holdIncremental
                     (IntMap.fromList [(0, firstOne), (1, e)])
                     (PatchIntMap (IntMap.singleton 2 (Just (overMerges 5 e))) <$ ffilter (== 2) e)
                 pure $ mergeWith (+) [fmapCheap sum (mergeIntIncremental members), e]
             )
             [(1, 3), (2, 4), (3, 9)]
             CanStillOccurAfterTheLastFrame
       , caseTree $
           Case
             "a switch whose current parent is a switch that dies, with a hold that can still change"
             (Just inputThatCanOccur)
             ( \e -> do
                 firstOne <- headE e
                 inner <- switch <$> hold firstOne (never <$ firstOne)
                 outer <- switch <$> hold inner (e <$ ffilter (== 2) e)
                 pure $ mergeWith (+) [outer, e]
             )
             [(1, 2), (2, 2), (3, 6)]
             CanStillOccurAfterTheLastFrame
       , caseTree $
           Case
             "a switch whose current parent is a switch that dies, with a hold that can't change"
             (Just inputThatCanOccur)
             ( \e -> do
                 firstOne <- headE e
                 inner <- switch <$> hold firstOne (never <$ firstOne)
                 switch <$> hold inner never
             )
             [(1, 1)]
             (DiesAfterFrame 1)
       , caseTree $
           Case
             "a switch whose current parent the host retires, with a hold that another root can change"
             (Just retiredInput)
             ( \e -> do
                 (otherRoot, _) <- newEventAndTrigger
                 switch <$> hold e (e <$ (otherRoot :: Event T ()))
             )
             [(1, 1)]
             CanStillOccurAfterTheLastFrame
       , caseTree $
           Case
             "a switch whose current parent and hold event the host retires"
             (Just retiredInput)
             (\e -> switch <$> hold e (never <$ ffilter (== 5) e))
             [(1, 1)]
             (DiesAfterFrame 2)
       ]

-- | 'sampleIsConstant' reports a hold as constant from the frame in which its
-- event died.
holdCases :: TestTree
holdCases =
  testGroup "a hold" $
    let initial = 100
    in [ testGroup
           (caseName baseCase)
           [ testCase (show mode) $ do
               (_, values, constants) <- runSpiderHost $
                 runFrames mode (caseInput baseCase) (caseBuild baseCase >=> hold initial) sample $ \b ->
                   snd <$> runHostFrame (S.SpiderHostFrame $ S.sampleIsConstant $ S.unSpiderBehavior b)
               assertEqual
                 "behavior values"
                 [ (sampleFrame, foldl (const id) initial [value | (frame, value) <- caseOccurrences baseCase, frame < sampleFrame])
                 | sampleFrame <- [0 .. lastFrame]
                 ]
                 values
               assertEqual
                 "behavior becomes constant at"
                 [ ( frame
                   , case caseDeath baseCase of
                       DeadAtBuild -> True
                       DiesAfterFrame frameOfDeath -> frame >= frameOfDeath
                       CanStillOccurAfterTheLastFrame -> False
                   )
                 | frame <- [0 .. lastFrame]
                 ]
                 constants
           | mode <- [WithoutExplicitGarbageCollection, GarbageCollectBeforeEachCheck]
           ]
       | baseCase <- baseCases
       ]
         <> [ caseTree $
                Case
                  "on now, built in a later frame"
                  (Just inputThatCanOccur)
                  ( \e -> do
                      buildTime <- now
                      holds <- hold (constant 100) $ pushAlways (\_ -> hold 50 (0 <$ buildTime)) e
                      pure $ pushAlways (\_ -> sample =<< sample holds) e
                  )
                  [(1, 100), (2, 50), (3, 50)]
                  CanStillOccurAfterTheLastFrame
            ]

-- | Every node of a cycle has a parent in the cycle, so only a root event
-- search finds out that no input can fire it.
cycleCases :: TestTree
cycleCases =
  testGroup "a cycle" $
    let swapCycle :: Event T Int -> HostFrame T (Event T Int)
        swapCycle first = do
          rec pair <- foldDyn (const swap) (first, never) switched
              let switched = switch (fst <$> current pair)
          pure switched
        assignableCycle :: Event T Int -> HostFrame T (Event T Int)
        assignableCycle input = do
          rec currentParentHold <- hold never $ leftmost [fmapCheap (const never) switched, input <$ input]
              let switched = switch currentParentHold
          pure switched
        selfEditing :: Event T Int -> Event T (PatchIntMap (Event T Int)) -> HostFrame T (Event T Int)
        selfEditing member removal = do
          rec let out = mergeIntIncremental parents
              parents <- holdIncremental (IntMap.singleton 0 member) $ leftmost [removal, PatchIntMap IntMap.empty <$ out]
          pure $ fmapCheap sum out
    in [ testGroup "that no input can fire has died" $
           [ caseTree $ Case name Nothing (\_ -> build =<< swapCycle never) [] (DiesAfterFrame 0)
           | (name, build) <-
               [ ("leftmost over a swap cycle", \e -> pure $ leftmost [e, never])
               , ("a headE over a swap cycle", headE)
               , ("a coincidence whose outer event is a swap cycle", pure . coincidence . fmapCheap (const never))
               , ("a fanInt selection over a swap cycle", \e -> pure $ selectInt (fanInt (fmapCheap (IntMap.singleton 1) e)) 1)
               ]
           ]
             <> [ caseTree $
                    Case
                      "a collection whose only patches come from its own output"
                      Nothing
                      ( \_ -> do
                          rec let out = mergeIntIncremental parents
                              parents <- holdIncremental IntMap.empty (PatchIntMap IntMap.empty <$ out)
                          pure $ fmapCheap sum out
                      )
                      []
                      (DiesAfterFrame 0)
                , caseTree $
                    Case
                      "a cycle whose only outside event is now"
                      Nothing
                      ( \_ -> do
                          buildTime <- now
                          rec currentParentHold <- hold never $ leftmost [fmapCheap (const never) switched, never <$ buildTime]
                              let switched = switch currentParentHold
                          pure switched
                      )
                      []
                      (DiesAfterFrame 0)
                ]
       , testGroup
           "that an input can still fire"
           [ caseTree $
               Case
                 "a swap cycle that an idle input reaches"
                 (Just idleInput)
                 swapCycle
                 []
                 CanStillOccurAfterTheLastFrame
           , caseTree $
               Case
                 "an assignable cycle that an idle input reaches"
                 (Just idleInput)
                 assignableCycle
                 []
                 CanStillOccurAfterTheLastFrame
           ]
       , testGroup
           "that no root event can fire any more"
           [ caseTree $
               Case
                 "an assignable cycle whose idle input the host retires"
                 (Just retiredIdleInput)
                 assignableCycle
                 []
                 (DiesAfterFrame 2)
           , caseTree $
               Case
                 "a switch that two collections reach in different frames"
                 (Just inputThatCanOccur)
                 ( \e -> do
                     (secondRoot, _) <- newEventAndTrigger
                     switchToSecond <- headE (ffilter (== 2) e)
                     rec secondSwitchHold <- hold firstSwitch never
                         let secondSwitch = switch secondSwitchHold
                         firstSwitchHold <- hold secondRoot (secondSwitch <$ switchToSecond)
                         let firstSwitch = switch firstSwitchHold
                     let emptiedIn frame = do
                           removal <- headE (PatchIntMap (IntMap.singleton 0 Nothing) <$ ffilter (== frame) e)
                           parents <- holdIncremental (IntMap.singleton 0 secondRoot) (leftmost [removal, PatchIntMap IntMap.empty <$ firstSwitch])
                           pure $ fmapCheap sum (mergeIntIncremental parents)
                     first <- emptiedIn 1
                     second <- emptiedIn 2
                     pure $ leftmost [first, second]
                 )
                 []
                 (DiesAfterFrame 2)
           , caseTree $
               Case
                 "a swap cycle after its input fired"
                 (Just inputThatCanOccur)
                 swapCycle
                 [(1, 1)]
                 (DiesAfterFrame 1)
           , caseTree $
               Case
                 "a cycle whose path to a root event runs through a parent that a switch drops"
                 (Just retiredInput)
                 ( \e -> do
                     (secondRoot, _) <- newEventAndTrigger
                     rec droppingSwitchHold <- hold never (never <$ rootSwitch)
                         let droppingSwitch = switch droppingSwitchHold
                         rootSwitchHold <- hold secondRoot (droppingSwitch <$ e)
                         let rootSwitch = switch rootSwitchHold
                     pure droppingSwitch
                 )
                 []
                 (DiesAfterFrame 2)
           , caseTree $
               Case
                 "a cycle whose path to a root event runs through a member that a patch removes"
                 (Just retiredInput)
                 ( \e -> do
                     (secondRoot, _) <- newEventAndTrigger
                     rec droppingSwitchHold <- hold never (never <$ mergedMembers)
                         let droppingSwitch = switch droppingSwitchHold
                         members <-
                           holdIncremental
                             (IntMap.singleton 0 secondRoot)
                             (PatchIntMap (IntMap.fromList [(0, Nothing), (1, Just droppingSwitch)]) <$ e)
                         let mergedMembers = mergeIntIncremental members
                     pure droppingSwitch
                 )
                 []
                 (DiesAfterFrame 2)
           ]
       , testGroup
           "a collection that empties itself"
           [ caseTree $
               Case
                 "with only its own output left to patch it"
                 (Just inputThatCanOccur)
                 ( \e -> do
                     removal <- headE (PatchIntMap (IntMap.singleton 0 Nothing) <$ e)
                     selfEditing e removal
                 )
                 [(1, 1)]
                 (DiesAfterFrame 1)
           , caseTree $
               Case
                 "with a patch event that can still fire"
                 (Just inputThatCanOccur)
                 (\e -> selfEditing e (PatchIntMap (IntMap.singleton 0 Nothing) <$ e))
                 [(1, 1)]
                 CanStillOccurAfterTheLastFrame
           ]
       ]

retiredInputDoesntFire :: TestTree
retiredInputDoesntFire = testCase "retired input can't fire" $ do
  occurrences <- runSpiderHost $ do
    (input, trigger, retire) <- newEventWithTrigger
    Just handle <- runHostFrame $ subscribeEventUntilEnd (pure ()) (input :: Event T Int)
    let fireAndRead value = fireEventsAndRead [trigger ==> value] $ readEvent handle
    beforeRetirement <- fireAndRead 1
    liftIO retire
    afterRetirement <- fireAndRead 2
    pure (beforeRetirement, afterRetirement)
  occurrences @?= (Just 1, Nothing)

rootRetiredMoreThanOnce :: TestTree
rootRetiredMoreThanOnce = testCase "a root retired more than once" $ do
  teardowns <- newIORef (0 :: Int)
  onEndRuns <- newIORef (0 :: Int)
  occurrenceAfterRetirement <- runSpiderHost $ do
    (input, trigger, retire) <- newLazyEventWithTrigger $ \_ -> pure $ modifyIORef' teardowns succ
    Just handle <-
      runHostFrame $
        subscribeEventUntilEnd (modifyIORef' onEndRuns succ) (input :: Event T Int)
    liftIO $ retire *> retire
    runHostFrame (pure ())
    liftIO retire
    fireEventsAndRead [trigger ==> 1] $ readEvent handle
  occurrenceAfterRetirement @?= Nothing
  readIORef teardowns >>= (@?= 1)
  readIORef onEndRuns >>= (@?= 1)

retiredKeyedRoot :: TestTree
retiredKeyedRoot = testCase "a retired root with two keys" $ do
  teardowns <- newIORef (0 :: Int)
  onEndRuns <- newIORef (0 :: Int)
  (onEndRunsAfterRetirement, hasDiedAfterRetirement) <- runSpiderHost $ do
    (selector, _, retire) <- newFanEventWithTrigger $ \_ _ ->
      pure $ modifyIORef' teardowns succ
    let keyEvent :: Int -> Event T Int
        keyEvent key = select selector (Const2 key)
    handles <- runHostFrame $ forM [1, 2] $ \key ->
      subscribeEventUntilEnd (modifyIORef' onEndRuns succ) (keyEvent key)
    liftIO retire
    runHostFrame (pure ())
    runs <- liftIO $ readIORef onEndRuns
    keysHaveDied <- runHostFrame $ forM [1, 2] $ \key ->
      isNothing <$> subscribeEventUntilEnd (pure ()) (keyEvent key)
    _ <- liftIO $ evaluate (handles `seq` ())
    pure (runs, keysHaveDied)
  onEndRunsAfterRetirement @?= 2
  hasDiedAfterRetirement @?= [True, True]
  readIORef teardowns >>= (@?= 2)
