{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests of the written value of DynamicWriterT's keyed traversals. Each
-- child tells @[100 * childId + value]@, where @value@ is the latest change
-- for that child, so the written value shows each child's value and order.
module Main where

import Control.Monad
import Data.Functor.Identity
import Data.Functor.Misc
import qualified Data.IntMap as IntMap
import qualified Data.Map as Map
import Data.Patch.MapWithMove (moveMapKey)
import Data.These
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Reflex
import Test.Run

main :: IO ()
main = do
  let changesOfTwoChildren = map (Just . That) [(1, 5), (2, 9)]
      writtenAfterChanges = [[Just [105, 200]], [Just [105, 209]]]
  defaultMain $
    testGroup
      "DynamicWriterT"
      [ testCase "traverseIntMapWithKeyWithAdjust writes value changes" $ do
          written <- runApp' (writtenByTraversal pure intMapTraversal) changesOfTwoChildren
          written @?= writtenAfterChanges
      , testCase "traverseDMapWithKeyWithAdjust writes value changes" $ do
          written <- runApp' (writtenByTraversal pure mapTraversal) changesOfTwoChildren
          written @?= writtenAfterChanges
      , testCase "mapMapWithAdjustWithMove writes value changes" $ do
          written <- runApp' (writtenByTraversal pure movingMapTraversal) changesOfTwoChildren
          written @?= writtenAfterChanges
      , testCase "mapMapWithAdjustWithMove writes value changes and moves" $ do
          -- The traversal applies a patch in the frame after its input, so the
          -- changes go through 'performEvent' to arrive in that frame too. The
          -- third step moves child 1 and changes it in the same frame.
          written <-
            runApp'
              (writtenByTraversal (performEvent . fmap pure) movingMapTraversal)
              [ Just $ That (1, 5)
              , Just $ This (moveMapKey 1 3)
              , Just $ These (moveMapKey 3 0) (1, 7)
              , Just $ That (2, 9)
              ]
          written @?= [[Nothing, Just [105, 200]], [Nothing, Just [200, 105]], [Nothing, Just [107, 200]], [Nothing, Just [107, 209]]]
      ]

-- | A keyed traversal of DynamicWriterT that starts with the children 1 and 2.
type Traversal t m patch =
  (Int -> DynamicWriterT t [Int] m ()) -> Event t patch -> DynamicWriterT t [Int] m ()

writtenByTraversal
  :: (Reflex t, MonadHold t m)
  => (Event t (Int, Int) -> m (Event t (Int, Int)))
  -> Traversal t m patch
  -> Event t (These patch (Int, Int))
  -> m (Event t [Int])
writtenByTraversal delayChanges traversal input = do
  let patches = fmapMaybe (these Just (const Nothing) (\patch _ -> Just patch)) input
  changes <- delayChanges $ fmapMaybe (these (const Nothing) Just (\_ change -> Just change)) input
  ((), written) <- runDynamicWriterT $ traversal (tellLatestValueOf changes) patches
  pure $ updated written

tellLatestValueOf :: (Reflex t, MonadHold t m) => Event t (Int, Int) -> Int -> DynamicWriterT t [Int] m ()
tellLatestValueOf changes childId = do
  latest <- holdDyn 0 $ fmapMaybe (\(target, value) -> if target == childId then Just value else Nothing) changes
  tellDyn $ (\value -> [100 * childId + value]) <$> latest

intMapTraversal :: (Reflex t, Adjustable t m, MonadHold t m) => Traversal t m (PatchIntMap ())
intMapTraversal child patches =
  void $ traverseIntMapWithKeyWithAdjust (\childId () -> child childId) (IntMap.fromList [(1, ()), (2, ())]) patches

mapTraversal :: (Reflex t, Adjustable t m, MonadHold t m) => Traversal t m (PatchMap Int ())
mapTraversal child patches = do
  void $
    traverseDMapWithKeyWithAdjust @_ @_ @(Const2 Int ()) @Identity @Identity
      (\(Const2 childId) (Identity ()) -> Identity <$> child childId)
      (mapToDMap $ Map.fromList [(1, ()), (2, ())])
      (const2PatchDMapWith Identity <$> patches)

movingMapTraversal :: (Reflex t, Adjustable t m, MonadHold t m) => Traversal t m (PatchMapWithMove Int ())
movingMapTraversal child patches =
  void $ mapMapWithAdjustWithMove (\childId () -> child childId) (Map.fromList [(1, ()), (2, ())]) patches
