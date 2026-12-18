{-# LANGUAGE LambdaCase #-}

-- | Tests "Reflex.Spider.LinkCutTree" against a map of parent pointers.
module Main (main) where

import qualified Data.IntMap.Strict as IntMap
import Test.Tasty
import Test.Tasty.QuickCheck

import Reflex.Spider.LinkCutTree

main :: IO ()
main =
  defaultMain $
    testProperty "a link-cut tree agrees with parent pointers" $
      forAll (choose (1, 30)) $ \size ->
        forAllShrink (listOf (forestOperation size)) (shrinkList (const [])) $
          linkCutTreeMatchesParentPointers size

data ForestOperation
  = LinkToParent Int Int
  | CutFromParent Int
  | FindRoot Int
  | FindParent Int
  deriving (Show)

forestOperation :: Int -> Gen ForestOperation
forestOperation size =
  frequency
    [ (4, LinkToParent <$> node <*> node)
    , (2, CutFromParent <$> node)
    , (2, FindRoot <$> node)
    , (2, FindParent <$> node)
    ]
  where
    node = choose (0, size - 1)

-- | A link applies only to a node without a parent and a parent in another tree.
linkCutTreeMatchesParentPointers :: Int -> [ForestOperation] -> Property
linkCutTreeMatchesParentPointers size operations = ioProperty $ do
  nodes <- IntMap.fromList . zip [0 ..] <$> traverse newLinkCutNode [0 .. size - 1]
  let nodeAt = (nodes IntMap.!)
      rootIn parents index = maybe index (rootIn parents) $ IntMap.lookup index parents
      checkRoot parents index = do
        let expected = rootIn parents index
        root <- linkCutValue <$> findRoot (nodeAt index)
        pure ["root of " <> show index <> ": " <> show root <> " instead of " <> show expected | root /= expected]
      checkParent parents index = do
        let expected = IntMap.lookup index parents
        parent <- fmap linkCutValue <$> parentInForest (nodeAt index)
        pure ["parent of " <> show index <> ": " <> show parent <> " instead of " <> show expected | parent /= expected]
      continueUnless problems continue =
        problems >>= \case
          [] -> continue
          found -> pure found
      run parents = \case
        [] -> concat <$> traverse (\index -> (<>) <$> checkRoot parents index <*> checkParent parents index) [0 .. size - 1]
        LinkToParent child parent : rest
          | IntMap.member child parents || rootIn parents parent == child -> run parents rest
          | otherwise -> link (nodeAt child) (nodeAt parent) *> run (IntMap.insert child parent parents) rest
        CutFromParent index : rest -> cut (nodeAt index) *> run (IntMap.delete index parents) rest
        FindRoot index : rest -> continueUnless (checkRoot parents index) (run parents rest)
        FindParent index : rest -> continueUnless (checkParent parents index) (run parents rest)
  problems <- run IntMap.empty operations
  pure $ counterexample (unlines problems) $ null problems
