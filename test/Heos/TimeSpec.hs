-- | Times read from the config: a positive number of seconds, or the
--   config does not load. "heartbeatDelay: 30" is fine; 0 would make the
--   heartbeat spin without a pause, and a negative commandTimeout would
--   wait for a reply for ever.
module Heos.TimeSpec (spec) where

import Data.Aeson (eitherDecode)
import Data.ByteString.Lazy (ByteString)
import Data.Either (isLeft)
import Heos.Time (Seconds (..), toMicros)
import Test.Hspec

-- What the config's number becomes: Right the time, or Left the complaint.
readSeconds :: ByteString -> Either String Seconds
readSeconds = eitherDecode

spec :: Spec
spec = do
  describe "Seconds from the config" $ do
    it "takes a whole number of seconds" $
      readSeconds "30" `shouldBe` Right (Seconds 30)

    it "takes a fraction of a second" $
      readSeconds "0.5" `shouldBe` Right (Seconds 0.5)

    -- A heartbeat with no pause between beats holds the send lock for good.
    it "refuses zero" $
      readSeconds "0" `shouldSatisfy` isLeft

    -- A negative timeout means "no timeout" to System.Timeout.
    it "refuses a negative number" $
      readSeconds "-5" `shouldSatisfy` isLeft

    -- Too big for a Double: it reads as infinity, which toMicros would
    -- round into a number that means nothing.
    it "refuses a number that reads as infinity" $
      readSeconds "1e999" `shouldSatisfy` isLeft

    it "refuses a string" $
      readSeconds "\"soon\"" `shouldSatisfy` isLeft

    -- The complaint is what the user sees when the daemon refuses to
    -- start: it has to say what was wrong with the number.
    it "says what it expected" $
      readSeconds "-5" `shouldSatisfy` either (\msg -> "positive" `elem` words msg) (const False)

  describe "toMicros" $ do
    it "turns seconds into microseconds" $ do
      toMicros (Seconds 1) `shouldBe` 1000000
      toMicros (Seconds 0.2) `shouldBe` 200000
