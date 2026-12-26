{-# LANGUAGE CPP #-}

module Reflex.Spider.DebugFlags
  ( debugFrame
  , debugCycles
  ) where

#ifdef DEBUG
#define DEBUG_FRAME
#endif

debugFrame :: Bool
#ifdef DEBUG_FRAME
debugFrame = True
#else
debugFrame = False
#endif

debugCycles :: Bool
#ifdef DEBUG_CYCLES
debugCycles = True
#else
debugCycles = False
#endif
