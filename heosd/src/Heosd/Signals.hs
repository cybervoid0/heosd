-- | Ending the program in an orderly way when it is told to.
module Heosd.Signals (untilToldToEnd) where

import Control.Concurrent (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Concurrent.Async (race_)
import Control.Exception (finally)
import Control.Monad (forM_, void)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)

-- | Run an action until it ends by itself or the program is told to end:
--   Ctrl-C, or the SIGTERM of a client or of systemd. Then run the second
--   action. Left to itself, SIGTERM would end the program on the spot.
--
--   A repeated signal changes nothing: after npx, one Ctrl-C arrives twice,
--   from the terminal and from the launcher. SIGHUP is left alone: under
--   nohup it is ignored, and a handler here would undo that.
untilToldToEnd :: IO () -> IO () -> IO ()
untilToldToEnd act cleanup = do
  told <- newEmptyMVar
  forM_ [sigINT, sigTERM] $ \signal -> installHandler signal (Catch (void (tryPutMVar told ()))) Nothing
  race_ (takeMVar told) act `finally` cleanup
