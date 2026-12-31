-- | Times read from the config: a positive number of seconds, or the
--   config does not load. "heartbeatDelay: 30" is fine; 0 would make the
--   heartbeat spin without a pause, and a negative commandTimeout would
--   wait for a reply for ever.
module Heosd.ConfigSpec (spec) where

import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Yaml (decodeEither', prettyPrintParseException)
import Heosd.Config (Config (..), DeviceConfig (..), RetryConfig (..), Seconds (..), emptyConfig)
import Test.Hspec

-- What the config's number becomes: Right the time, or Left the complaint.
readSeconds :: ByteString -> Either String Seconds
readSeconds = either (Left . prettyPrintParseException) Right . decodeEither'

readConfig :: ByteString -> Either String Config
readConfig = either (Left . prettyPrintParseException) Right . decodeEither'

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

    it "refuses an absurdly big number" $
      readSeconds "1e9999" `shouldSatisfy` isLeft

    it "refuses a string" $
      readSeconds "soon" `shouldSatisfy` isLeft

    -- The complaint is what the user sees when the daemon refuses to
    -- start: it has to say what was wrong with the number.
    it "says what it expected" $
      readSeconds "-5" `shouldSatisfy` either ("positive number of seconds" `isInfixOf`) (const False)

  -- What the user gets by commenting out the whole example.
  describe "a config that sets nothing" $
    it "means the defaults" $
      map readConfig ["", "\n", "# device:\n#   playerName: Kitchen\n", "{}", "device:\nmcp:\n"]
        `shouldBe` replicate 5 (Right emptyConfig)

  describe "the device section" $ do
    it "reads the name of the player, spaces and all" $
      fmap (fmap (.playerName) . (.device)) (readConfig "device:\n  playerName: Living Room\n")
        `shouldBe` Right (Just (Just "Living Room"))

    it "reads its times" $ do
      let yaml = "device:\n  commandTimeout: 7\n  heartbeatDelay: 0.5\n  retry:\n    base: 1\n    cap: 60\n"
          times :: DeviceConfig -> (Maybe Seconds, Maybe Seconds, Maybe RetryConfig)
          times d = (d.commandTimeout, d.heartbeatDelay, d.retry)
      fmap (fmap times . (.device)) (readConfig yaml)
        `shouldBe` Right (Just (Just (Seconds 7), Just (Seconds 0.5), Just (RetryConfig (Seconds 1) (Seconds 60))))
