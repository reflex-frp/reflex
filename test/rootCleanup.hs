import Control.Concurrent
import Control.Monad
import Data.IORef
import System.Exit
import System.Mem

import Reflex
import Reflex.Host.Class

main :: IO ()
main = do
  numSubscriptions <- newIORef 0
  replicateM_ 1000 $ do
    runSpiderHost $ do
      (e, _, _) <- newLazyEventWithTrigger $ \_ -> do
        modifyIORef' numSubscriptions succ
        return $ modifyIORef' numSubscriptions pred
      _ <- runHostFrame $ hold () e
      return ()
    replicateM_ 100 $ do
      performMajorGC
      threadDelay 1
  n <- readIORef numSubscriptions
  if n == 0
    then putStrLn "Succeeded"
    else putStrLn "Failed" >> exitFailure
