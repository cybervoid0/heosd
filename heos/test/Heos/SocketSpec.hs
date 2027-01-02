module Heos.SocketSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel)
import Control.Concurrent.Async qualified as Async
import Control.Exception (ErrorCall (..), throwIO, uninterruptibleMask_)
import GHC.Clock (getMonotonicTime)
import Heos.Internal (interruptibly)
import System.Timeout (timeout)
import Test.Hspec

-- Stands in for a wait inside the system on Windows: two seconds, during
-- which neither a timeout nor a cancellation gets through.
deafWait :: IO ()
deafWait = uninterruptibleMask_ (threadDelay 2_000_000)

spec :: Spec
spec = describe "interruptibly" $ do
  it "returns what the action returns" $
    interruptibly (pure 'x') `shouldReturn` 'x'

  it "throws what the action throws" $
    interruptibly (throwIO (ErrorCall "refused") :: IO ()) `shouldThrow` errorCall "refused"

  it "lets a timeout end a wait that cannot be interrupted" $ do
    took <- timed $ timeout 50_000 (interruptibly deafWait) `shouldReturn` Nothing
    took `shouldSatisfy` (< 1)

  it "lets a cancellation end it too" $ do
    took <- timed $ do
      waiting <- Async.async (interruptibly deafWait)
      threadDelay 50_000
      cancel waiting
    took `shouldSatisfy` (< 1)

-- How many seconds the action takes.
timed :: IO () -> IO Double
timed act = do
  began <- getMonotonicTime
  act
  ended <- getMonotonicTime
  pure (ended - began)
