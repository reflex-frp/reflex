{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE UndecidableInstances #-}
-- for the deprecated PostBuildT instance
{-# OPTIONS_GHC -Wno-deprecations #-}

-- | DEPRECATED module. Use 'now' instead of 'getPostBuild'.
module Reflex.PostBuild.Class
  ( PostBuild (..)
  ) where

import Control.Monad.Reader
import Control.Monad.State
import qualified Control.Monad.State.Strict as Strict

import Reflex.BehaviorWriter.Base (BehaviorWriterT)
import Reflex.Class
import Reflex.DynamicWriter.Base (DynamicWriterT)
import Reflex.EventWriter.Base (EventWriterT)
import Reflex.PostBuild.Base (PostBuildT)
import Reflex.Profiled (ProfiledM, ProfiledTimeline)
import Reflex.Query.Base (QueryT)
import Reflex.Requester.Base (RequesterT)
import Reflex.TriggerEvent.Base (TriggerEventT)

{-# DEPRECATED PostBuild "Use MonadHold instead." #-}
{-# DEPRECATED getPostBuild "Use now instead." #-}
class (Reflex t, Monad m, MonadHold t m) => PostBuild t m | m -> t where
  getPostBuild :: m (Event t ())
  getPostBuild = now

instance (Reflex t, MonadHold t m) => PostBuild t (ReaderT r m)

instance (Reflex t, MonadHold t m) => PostBuild t (StateT s m)

instance (Reflex t, MonadHold t m) => PostBuild t (Strict.StateT s m)

instance (Reflex t, MonadHold t m) => PostBuild t (PostBuildT t m)

instance (Reflex t, MonadHold t m) => PostBuild t (TriggerEventT t m)

instance (Reflex t, MonadHold t m) => PostBuild t (RequesterT t request response m)

instance (Reflex t, MonadHold t m) => PostBuild t (EventWriterT t w m)

instance (Reflex t, MonadHold t m) => PostBuild t (DynamicWriterT t w m)

instance (Reflex t, MonadHold t m) => PostBuild t (BehaviorWriterT t w m)

instance (Reflex t, MonadHold t m) => PostBuild t (QueryT t q m)

instance (Reflex t, MonadHold t m) => PostBuild (ProfiledTimeline t) (ProfiledM m)
