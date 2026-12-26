{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
-- SpecConstr would pass the fields of a node to a copy of 'splay' and build
-- the node again for every 'rotate'.
{-# OPTIONS_GHC -fno-spec-constr #-}

-- | A link-cut tree (Sleator and Tarjan): a forest of rooted trees with link,
-- cut and find-root in amortized O(log n) time. The tree splits each rooted
-- tree into paths, and keeps each path in a splay tree ordered by depth. A
-- node of a splay tree points to its splay parent; the root of a splay tree
-- points instead to the parent, in the rooted tree, of the top node of its
-- path (the path-parent).
module Reflex.Spider.LinkCutTree
  ( LinkCutNode
  , newLinkCutNode
  , linkCutValue
  , link
  , cut
  , findRoot
  , parentInForest
  ) where

import Control.Exception (evaluate)
import Control.Monad
import Data.IORef

import Reflex.Spider.DebugFlags (debugFrame)

data LinkCutNode a = LinkCutNode
  { linkCutParent :: !(IORef (Link a))
  -- ^ The splay parent, or the path-parent at the root of a splay tree.
  , linkCutShallower :: !(IORef (Link a))
  -- ^ The left child in the splay tree: the part of the path above the node.
  , linkCutDeeper :: !(IORef (Link a))
  -- ^ The right child in the splay tree: the part of the path below the node.
  , linkCutSelf :: Link a
  -- ^ A 'Link' to this node, so that writing a pointer to it does not
  -- allocate. It's lazy because it refers to the node itself, and
  -- 'newLinkCutNode' evaluates it.
  , linkCutValue :: !a
  -- ^ Strict, so that the node doesn't keep the thunk of its value alive.
  }

instance Eq (LinkCutNode a) where
  a == b = linkCutParent a == linkCutParent b

-- | Not unpacked: an unpacked 'LinkTo' would copy the fields of the node, and
-- each use of the node would allocate it again.
data Link a = NoLink | LinkTo {-# NOUNPACK #-} !(LinkCutNode a)

-- | A new tree with one node.
newLinkCutNode :: a -> IO (LinkCutNode a)
newLinkCutNode value = do
  parentRef <- newIORef NoLink
  shallowerRef <- newIORef NoLink
  deeperRef <- newIORef NoLink
  let node = LinkCutNode parentRef shallowerRef deeperRef self value
      self = LinkTo node
  _ <- evaluate self
  pure node

isLinkTo :: LinkCutNode a -> Link a -> Bool
isLinkTo node = \case
  NoLink -> False
  LinkTo other -> other == node

setParent :: Link a -> Link a -> IO ()
setParent child parent = case child of
  NoLink -> pure ()
  LinkTo childNode -> writeIORef (linkCutParent childNode) parent

-- | The node's parent in its splay tree, or 'NoLink' at the root of a splay
-- tree, whose parent pointer is empty or a path-parent.
splayParent :: LinkCutNode a -> IO (Link a)
splayParent node =
  readIORef (linkCutParent node) >>= \case
    NoLink -> pure NoLink
    parentLink@(LinkTo parent) -> do
      shallower <- readIORef $ linkCutShallower parent
      deeper <- readIORef $ linkCutDeeper parent
      pure $! if isLinkTo node shallower || isLinkTo node deeper then parentLink else NoLink

isShallowerChildOf :: LinkCutNode a -> LinkCutNode a -> IO Bool
child `isShallowerChildOf` parent = isLinkTo child <$> readIORef (linkCutShallower parent)

-- | Moves a node that is not the root of its splay tree one level up.
rotate :: LinkCutNode a -> IO ()
rotate node =
  readIORef (linkCutParent node) >>= \case
    NoLink -> error "Reflex.Spider.LinkCutTree.rotate: the node is the root of its splay tree"
    LinkTo parent -> do
      grandparentLink <- readIORef $ linkCutParent parent
      grandparentInSplayTree <- splayParent parent
      nodeIsShallower <- node `isShallowerChildOf` parent
      let !(sideOfNode, sideOfParent) =
            if nodeIsShallower
              then (linkCutShallower, linkCutDeeper)
              else (linkCutDeeper, linkCutShallower)
      -- The child of the node on the side of the parent moves to the parent.
      inner <- readIORef $ sideOfParent node
      writeIORef (sideOfNode parent) inner
      setParent inner $! linkCutSelf parent
      writeIORef (sideOfParent node) $! linkCutSelf parent
      case grandparentInSplayTree of
        NoLink -> pure ()
        LinkTo grandparent -> do
          parentIsShallower <- parent `isShallowerChildOf` grandparent
          let sideOfParentInGrandparent = if parentIsShallower then linkCutShallower else linkCutDeeper
          writeIORef (sideOfParentInGrandparent grandparent) $! linkCutSelf node
      -- At the root of the splay tree, this keeps the path-parent.
      writeIORef (linkCutParent node) grandparentLink
      writeIORef (linkCutParent parent) $! linkCutSelf node

-- | Makes the node the root of its splay tree.
splay :: LinkCutNode a -> IO ()
splay node =
  splayParent node >>= \case
    NoLink -> pure ()
    LinkTo parent -> do
      splayParent parent >>= \case
        NoLink -> pure ()
        LinkTo grandparent -> do
          nodeIsShallower <- node `isShallowerChildOf` parent
          parentIsShallower <- parent `isShallowerChildOf` grandparent
          rotate $ if nodeIsShallower == parentIsShallower then parent else node
      rotate node
      splay node

-- | Makes the path from the root of the node's tree to the node one splay
-- tree, with the node at its root and without deeper nodes.
access :: LinkCutNode a -> IO ()
access node = do
  splay node
  writeIORef (linkCutDeeper node) NoLink
  let climb =
        readIORef (linkCutParent node) >>= \case
          NoLink -> pure ()
          LinkTo pathParent -> do
            splay pathParent
            writeIORef (linkCutDeeper pathParent) $! linkCutSelf node
            rotate node
            climb
  climb

{-# INLINE furthestAlong #-}
furthestAlong :: (LinkCutNode a -> IORef (Link a)) -> LinkCutNode a -> IO (LinkCutNode a)
furthestAlong child = go
  where
    go current =
      readIORef (child current) >>= \case
        NoLink -> pure current
        LinkTo next -> go next

findRoot :: LinkCutNode a -> IO (LinkCutNode a)
findRoot node = do
  access node
  root <- furthestAlong linkCutShallower node
  splay root
  pure root

-- | Makes @parent@ the parent of @child@, which must be the root of its tree,
-- and in a tree other than the one of @parent@. A link within one tree would
-- make a cycle, on which every later operation of the tree loops, so
-- DEBUG_FRAME checks this.
link :: LinkCutNode a -> LinkCutNode a -> IO ()
link child parent = do
  when debugFrame $ do
    rootOfParent <- findRoot parent
    when (rootOfParent == child) $
      error "Reflex.Spider.LinkCutTree.link: the parent is in the tree of the child"
  access child
  readIORef (linkCutShallower child) >>= \case
    NoLink -> writeIORef (linkCutParent child) $! linkCutSelf parent
    LinkTo _ -> error "Reflex.Spider.LinkCutTree.link: the child has a parent"

-- | Removes the link from the node to its parent, so that the node becomes
-- the root of a tree that contains its descendants.
cut :: LinkCutNode a -> IO ()
cut node = do
  access node
  shallower <- readIORef $ linkCutShallower node
  setParent shallower NoLink
  writeIORef (linkCutShallower node) NoLink

parentInForest :: LinkCutNode a -> IO (Maybe (LinkCutNode a))
parentInForest node = do
  access node
  readIORef (linkCutShallower node) >>= \case
    NoLink -> pure Nothing
    LinkTo shallower -> do
      parent <- furthestAlong linkCutDeeper shallower
      splay parent
      pure $ Just parent
