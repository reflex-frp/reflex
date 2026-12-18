{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import System.Timeout (timeout)

import Reflex
import Reflex.Host.Headless (MonadHeadlessApp, runHeadlessApp)
import qualified Reflex.TriggerEvent.Class as TriggerEvent

main :: IO ()
main = do
  runHeadlessApp performAtStart :: IO ()
  occurrenceBeforeEnd <- timeout 10000000 (runHeadlessApp triggerAndMarkEndedAtStart :: IO Int)
  unless (occurrenceBeforeEnd == Just 1)
    $ fail
    $ "the occurrence before markEnded: "
      <> show occurrenceBeforeEnd

performAtStart :: MonadHeadlessApp t m => m (Event t ())
performAtStart = do
  pb <- now
  performEvent (pure <$> pb)

-- An occurrence that is queued before markEnded still occurs.
triggerAndMarkEndedAtStart :: MonadHeadlessApp t m => m (Event t Int)
triggerAndMarkEndedAtStart = do
  TriggerEvent.TriggerableEvent occurrences triggerOccurrence endOccurrences <- TriggerEvent.newTriggerableEvent
  start <- now
  performEvent_ $ liftIO (triggerOccurrence 1 (pure ()) *> endOccurrences) <$ start
  pure occurrences
