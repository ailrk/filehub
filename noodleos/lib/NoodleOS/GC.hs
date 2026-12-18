module NoodleOS.GC ( GC, start, stop ) where

import NoodleOS.Prelude
import Control.Concurrent.Suspend (sDelay)
import Control.Concurrent.Timer (TimerIO, repeatedTimer, stopTimer)


newtype GC = GC TimerIO


start :: NominalDiffTime -> [IO ()] -> IO GC
start interval actions = do
  t <- repeatedTimer run (sDelay (round interval))
  pure (GC t)
  where run = for_ actions \act -> act `catch` \(_ :: SomeException) -> pure ()


stop :: GC -> IO ()
stop (GC t) = stopTimer t
