-- |
-- Module      : Heos.Lock
-- Description : One at a time, and each to its end
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- For what the device has begun and nobody may cut in on.
module Heos.Lock (oneAtATime) where

import UnliftIO (MVar, MonadUnliftIO, asyncWithUnmask, finally, mask_, onException, putMVar, takeMVar, wait)

-- | Run the action while holding the lock. A caller that is cancelled goes
--   away at once, but the action still runs to its end, and the next one
--   waits for that: it runs in a thread of its own.
--
--   Two albums are added to the queue, and the first call is cancelled when
--   the device has just begun with it. The second album is still sent only
--   after the first one is in place.
oneAtATime :: (MonadUnliftIO m) => MVar () -> m a -> m a
oneAtATime lock act = mask_ $ do
  takeMVar lock
  let release = putMVar lock ()
  running <- asyncWithUnmask (\unmask -> unmask act `finally` release) `onException` release
  wait running
