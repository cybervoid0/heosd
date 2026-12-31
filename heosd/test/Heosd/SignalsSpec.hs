-- | The program told to end: what was begun has to be finished first.
module Heosd.SignalsSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Heosd.Signals (untilToldToEnd)
import System.Posix.Signals (raiseSignal, sigINT, sigTERM)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "untilToldToEnd" $ do
  -- The signal goes to this very process: without a handler it would end
  -- the tests on the spot. The second one is what npx adds to a Ctrl-C.
  forM_ [("SIGTERM", sigTERM), ("SIGINT", sigINT)] $ \(name, signal) ->
    it ("ends the action on " <> name <> ", and cleans up in peace") $ do
      cleaned <- newIORef False
      let act = raiseSignal signal >> raiseSignal signal >> threadDelay 60_000_000
          cleanup = threadDelay 100_000 >> raiseSignal signal >> threadDelay 100_000 >> writeIORef cleaned True
      timeout 3_000_000 (untilToldToEnd act cleanup) `shouldReturn` Just ()
      readIORef cleaned `shouldReturn` True

  it "cleans up when the action ends by itself" $ do
    cleaned <- newIORef False
    untilToldToEnd (pure ()) (writeIORef cleaned True)
    readIORef cleaned `shouldReturn` True
