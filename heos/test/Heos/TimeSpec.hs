-- | Timeouts and delays are written in seconds; the functions that wait
--   take microseconds.
module Heos.TimeSpec (spec) where

import Heos.Time (toMicros)
import Test.Hspec

spec :: Spec
spec =
  describe "toMicros" $ do
    it "turns seconds into microseconds" $
      toMicros 1 `shouldBe` 1_000_000

    it "keeps the fraction of a second" $
      toMicros 0.2 `shouldBe` 200_000
