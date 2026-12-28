-- |
-- Module      : Heos.Time
-- Description : Durations
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- Timeouts and delays are 'NominalDiffTime' from the @time@ package. A
-- plain number is that many seconds: @30@, @0.5@.
module Heos.Time (toMicros) where

import Data.Time (NominalDiffTime)

-- | The same time in microseconds, as 'System.Timeout.timeout',
--   'Control.Concurrent.threadDelay' and the policies of "Control.Retry"
--   take it.
--
-- > toMicros 0.5  -- 500000
toMicros :: NominalDiffTime -> Int
toMicros duration = round (duration * 1_000_000)
