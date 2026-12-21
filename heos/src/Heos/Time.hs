module Heos.Time (Seconds (..), toMicros) where

import Data.Aeson (FromJSON (..))

newtype Seconds = Seconds Double deriving (Show, Eq)

-- | Время из конфига: число секунд больше нуля. "heartbeatDelay: 30" даёт
--   Seconds 30; на 0, -5 и .inf разбор падает, и демон не стартует.
instance FromJSON Seconds where
  parseJSON v = do
    n <- parseJSON v
    if n > 0 && not (isInfinite n)
      then pure (Seconds n)
      else fail ("expected a positive number of seconds, got " <> show n)

toMicros :: Seconds -> Int
toMicros (Seconds s) = round (s * 1000000)