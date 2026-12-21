-- |
-- Module      : Heos.Time
-- Description : Durations
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- Timeouts and delays are given in seconds.
module Heos.Time (Seconds (..), toMicros) where

import Data.Aeson (FromJSON (..))

-- | A length of time in seconds; fractions are allowed.
newtype Seconds = Seconds Double deriving (Show, Eq)

-- | A positive, finite number: @30@ is @Seconds 30@; zero, negative
--   numbers and infinity are rejected.
instance FromJSON Seconds where
  parseJSON v = do
    n <- parseJSON v
    if n > 0 && not (isInfinite n)
      then pure (Seconds n)
      else fail ("expected a positive number of seconds, got " <> show n)

-- | The same time in microseconds, as 'System.Timeout.timeout' and
--   'Control.Concurrent.threadDelay' take it.
toMicros :: Seconds -> Int
toMicros (Seconds s) = round (s * 1000000)
