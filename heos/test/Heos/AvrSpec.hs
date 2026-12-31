module Heos.AvrSpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, readMVar, threadDelay)
import Control.Concurrent.Async (concurrently, wait, withAsync)
import Control.Concurrent.STM (atomically, newTVarIO, stateTVar)
import Control.Exception (try)
import Control.Monad (forever, void)
import Data.ByteString.Char8 qualified as BC
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import Heos.App (runApp)
import Heos.Error (AvrError (..), ConnectionError (..))
import Heos.FakeAmp (Script, ampParams, poweredAmp, replying, replyingWith, statefulAmp, withAmp, withAmpLoggingTo)
import Heos.FakeDevice (bounded, commandPath, complaints, doing, freePort, holding, loopback, replyTo, withFakeDevice)
import Heos.Internal (AvrCommand (..), AvrEnv, AvrParams (..), AvrResponse (..), decodeAvrLine, parseAddress, renderAvrCommand, withAvr)
import Heos.Internal qualified as Avr
import Heos.Logger (Logger, Severity (..), capturing)
import Heos.Operations (getPower, play, playAll, turnOff)
import Heos.Types (ContainerId (..), OnOff (..), Playable (..), SourceId (..))
import Network.Socket (tupleToHostAddress)
import Network.Socket.ByteString (recv, sendAll)
import Test.Hspec

-- The telnet side of the amplifier: ASCII lines ending in "\r", no
-- sequence numbers, and events ("MV45") mixed into the same stream as
-- replies. These tests run a fake amplifier on the loopback interface and
-- talk to it through 'withAvr', so the port comes from the OS and the
-- timeout from the test.

-- The library's command runs in the telnet connection's own monad; the
-- tests hold the open line itself and send over it from plain IO.
sendAvrCommand :: AvrEnv -> AvrCommand a -> IO a
sendAvrCommand line = runApp line . Avr.sendAvrCommand

-- The daemon's shape: one thread holds the line open (the supervisor's),
-- commands come from another (the server's). Opens the line to the
-- amplifier and holds it until it drops; meanwhile sends the command from
-- a thread of its own. Gives back how the line ended and how the command
-- did, each on its own: inside the action the command's error and the
-- reader's would race out of 'withAvr', and only one would be seen.
commandFromOutside :: Logger -> Script -> AvrCommand a -> IO (Either ConnectionError (), Either ConnectionError a)
commandFromOutside spy script cmd = do
  handed <- newEmptyMVar
  withAsync (readMVar handed >>= \conn -> try @ConnectionError (sendAvrCommand conn cmd)) $ \command -> do
    line <- try @ConnectionError . bounded $ withAmpLoggingTo spy script $ \conn ->
      putMVar handed conn >> holdForever
    answer <- wait command
    pure (void line, answer)

-- Keep the line until something from outside ends it.
holdForever :: IO ()
holdForever = forever (threadDelay maxBound)

spec :: Spec
spec = do
  describe "renderAvrCommand" $ do
    it "ends every command with a carriage return" $ do
      renderAvrCommand GetPower `shouldBe` "PW?\r"
      renderAvrCommand (SetPower On) `shouldBe` "PWON\r"
      renderAvrCommand (SetPower Off) `shouldBe` "PWSTANDBY\r"

  describe "decodeAvrLine" $ do
    it "reads the power status" $ do
      decodeAvrLine "PWON" `shouldBe` PowerStatus On
      decodeAvrLine "PWSTANDBY" `shouldBe` PowerStatus Off

    it "keeps an event it does not know as it came" $
      decodeAvrLine "MV45" `shouldBe` AvrResponseUnknown "MV45"

    it "matches the whole line, not a prefix" $
      decodeAvrLine "PWONX" `shouldBe` AvrResponseUnknown "PWONX"

  -- The amplifier confirms a change of power by reporting the new state.
  -- A report of the other state is not that confirmation: asked to switch
  -- on, "PWSTANDBY" means it is still off.
  describe "answerOf" $ do
    it "takes the state it asked for as the answer to SetPower" $ do
      Avr.answerOf (SetPower On) (PowerStatus On) `shouldBe` Just ()
      Avr.answerOf (SetPower Off) (PowerStatus Off) `shouldBe` Just ()

    it "does not take the other state as the answer to SetPower" $ do
      Avr.answerOf (SetPower On) (PowerStatus Off) `shouldBe` Nothing
      Avr.answerOf (SetPower Off) (PowerStatus On) `shouldBe` Nothing

  describe "sendAvrCommand" $ do
    it "asks PW? and reads the power status" $ do
      (status, sent) <- withAmp (replying (poweredAmp On)) $ \conn -> sendAvrCommand conn GetPower
      status `shouldBe` On
      sent `shouldBe` ["PW?"]

    it "reads standby as Off" $ do
      (status, _) <- withAmp (replying (poweredAmp Off)) $ \conn -> sendAvrCommand conn GetPower
      status `shouldBe` Off

    it "sends the new state and takes the echo as the answer" $ do
      ((), sent) <- withAmp (replying (poweredAmp On)) $ \conn -> sendAvrCommand conn (SetPower Off)
      sent `shouldBe` ["PWSTANDBY"]

    -- The device streams events on the same port; a volume change arriving
    -- between the question and the answer must not be taken for the answer.
    it "skips event lines until the answer arrives" $ do
      (status, _) <- withAmp (replying noisy) $ \conn -> sendAvrCommand conn GetPower
      status `shouldBe` On

    it "times out when the device stays silent" $ do
      (result, _) <- withAmp (replying (const "")) $ \conn -> try (sendAvrCommand conn GetPower)
      result `shouldBe` Left AvrNoReply

    -- The answer may come in two pieces; the reader joins them.
    it "reads an answer that arrives cut in two" $ do
      let split _ sock = do
            void (recv sock 1024)
            sendAll sock "PWSTA" >> threadDelay 20000 >> sendAll sock "NDBY\r"
            holding sock
      (status, _) <- withAmp split $ \conn -> sendAvrCommand conn GetPower
      status `shouldBe` Off

    -- One telnet client, one command at a time: the lock keeps a second
    -- command from reading the first one's answer.
    it "serialises concurrent commands and gives each its own answer" $ do
      answers <- newTVarIO ["PWON\r", "PWSTANDBY\r"]
      let inTurn _ = atomically $ stateTVar answers $ \case
            [] -> ("", [])
            (x : xs) -> (x, xs)
      ((a, b), sent) <- withAmp (replyingWith inTurn) $ \conn ->
        sendAvrCommand conn GetPower `concurrently` sendAvrCommand conn GetPower
      [a, b] `shouldMatchList` [On, Off]
      sent `shouldBe` ["PW?", "PW?"]

  -- Stage 34. The telnet side writes to the same log as the HEOS side;
  -- its lines must say they are about telnet, or a refused telnet port
  -- reads as "the HEOS device closed the connection".
  describe "what the telnet connection reports" $ do
    it "notes a served command below Warn, by name" $ do
      (spy, seen) <- capturing
      _ <- withAmpLoggingTo spy (replying (poweredAmp On)) $ \conn -> sendAvrCommand conn GetPower
      entries <- seen
      complaints entries `shouldBe` []
      map snd entries `shouldSatisfy` any (\msg -> "AVR" `isInfixOf` msg && "GetPower" `isInfixOf` msg)

    it "complains about a command the device left unanswered" $ do
      (spy, seen) <- capturing
      _ <- withAmpLoggingTo spy (replying (const "")) $ \conn -> try @AvrError (sendAvrCommand conn (SetPower Off))
      said <- complaints <$> seen
      said `shouldSatisfy` any (\msg -> "AVR" `isInfixOf` msg && "SetPower" `isInfixOf` msg)

    it "complains about a command cut short by the device hanging up" $ do
      (spy, seen) <- capturing
      _ <- commandFromOutside spy hangUpOnCommand GetPower
      complaints <$> seen >>= (`shouldSatisfy` any ("GetPower" `isInfixOf`))

    it "does not note a failed command as served" $ do
      (spy, seen) <- capturing
      _ <- withAmpLoggingTo spy (replying (const "")) $ \conn -> try @AvrError (sendAvrCommand conn GetPower)
      entries <- seen
      [msg | (sev, msg) <- entries, sev < Warn, "GetPower" `isInfixOf` msg] `shouldBe` []

    -- The telnet port can be closed while HEOS works: network control
    -- switched off in the amplifier's settings. That is no reason to fail:
    -- the action runs without a telnet line, and the complaint names the
    -- address that refused.
    it "hands over no connection, and complains with the address, when the telnet port is closed" $ do
      (spy, seen) <- capturing
      port <- freePort
      opened <- withAvr (Just (ampParams port){logger = spy}) loopback (pure . isJust)
      opened `shouldBe` False
      said <- complaints <$> seen
      said `shouldSatisfy` any (\msg -> "127.0.0.1" `isInfixOf` msg && show port `isInfixOf` msg)

    -- Switched off in the config ("avr: false"): no parameters, so no
    -- connection is tried and nothing is said about it. Not a failure,
    -- hence no complaint.
    it "hands over no connection when the telnet line is switched off" $ do
      opened <- withAvr Nothing loopback (pure . isJust)
      opened `shouldBe` False

    -- The amplifier holds the line: had it hung up, the reader could see
    -- that before the action ended, and the test would hang on a race.
    -- The one line is at Info, so the log shows the telnet line exists
    -- without debug turned on.
    it "says only that it connected, for a connection that opens and closes without a command" $ do
      (spy, seen) <- capturing
      _ <- withAmpLoggingTo spy (replying (const "")) $ \_ -> pure ()
      entries <- seen
      map fst entries `shouldBe` [Info]
      map snd entries `shouldSatisfy` all ("AVR: connected to 127.0.0.1:" `isPrefixOf`)

  -- Stage 34b. One thread reads the telnet socket all the time, not only
  -- while a command waits: it cuts the stream into lines, hands them to
  -- whoever waits, and notices the amplifier hanging up at once.
  describe "the telnet reader" $ do
    -- No command in flight, and the drop is still seen: withAvr ends with
    -- the error the reconnect loop restarts on.
    it "notices the amplifier hanging up without a command" $ do
      result <- try @ConnectionError . bounded $ withAmp hangUp (const holdForever)
      result `shouldSatisfy` either lost (const False)

    -- The command waits in another thread. It learns of the drop at once,
    -- as a lost connection: not AvrNoReply, which would say the amplifier
    -- was asked and kept quiet.
    it "fails a command waiting for its answer when the line drops" $ do
      (line, answer) <- commandFromOutside mempty hangUpOnCommand GetPower
      answer `shouldSatisfy` either lost (const False)
      line `shouldSatisfy` either lost (const False)

    -- A command sent from the action itself: its error and the reader's
    -- race out of withAvr. Both say the same, so whichever wins, the
    -- reconnect loop gets the error it restarts on.
    it "ends with a lost connection whichever notices the drop first" $ do
      result <- try @ConnectionError . bounded $ withAmp hangUpOnCommand (\conn -> sendAvrCommand conn GetPower)
      result `shouldSatisfy` either lost (const False)

    -- Events come whether anyone asked or not. With no command waiting
    -- they go nowhere, and the next answer is still the next answer.
    it "drops events that come between commands" $ do
      let chatty seen sock = sendAll sock "MV45\rSITUNER\r" >> replying (poweredAmp Off) seen sock
      (status, _) <- withAmp chatty $ \conn -> threadDelay 50000 >> sendAvrCommand conn GetPower
      status `shouldBe` Off

    -- A line with no end would grow the buffer for good.
    it "gives up on a line that never ends" $ do
      let endless _ sock = sendAll sock (BC.replicate 2000 'x') >> holding sock
      result <- try @ConnectionError . bounded $ withAmp endless (const holdForever)
      result `shouldSatisfy` either tooLong (const False)

  -- The power operations over a whole device whose telnet line goes to
  -- the fake amplifier: they must become the amplifier's own lines.
  describe "power operations" $ do
    it "switch and read the power over the telnet line" $ do
      amp <- statefulAmp On
      (power, sent) <- withAmp (replyingWith amp) $ \conn ->
        fst <$> withFakeDevice (Just conn) replyTo (doing (turnOff >> getPower))
      power `shouldBe` Off
      sent `shouldBe` ["PWSTANDBY", "PW?"]

  -- The device sends the address of a player as text.
  describe "parseAddress" $ do
    it "reads an address" $
      parseAddress "192.168.1.20" `shouldBe` Just (tupleToHostAddress (192, 168, 1, 20))

    it "refuses what is not one" $
      map parseAddress ["", "kitchen", "192.168.1", "300.1.1.1"] `shouldBe` replicate 4 Nothing

  -- Playing switches the amplifier on first: left alone, the player wakes
  -- it only some five seconds after the play command. The telnet line is
  -- a shortcut, not a condition: when it fails, the music still plays.
  describe "playing wakes the amplifier" $ do
    it "switches an amplifier in standby on, then plays" $ do
      amp <- statefulAmp Off
      ((_, cmds), sent) <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (doing play)
      sent `shouldBe` ["PW?", "PWON"]
      map commandPath cmds `shouldBe` ["player/set_play_state"]

    it "leaves an amplifier that is on alone" $ do
      (_, sent) <- withAmp (replying (poweredAmp On)) $ \conn ->
        withFakeDevice (Just conn) replyTo (doing play)
      sent `shouldBe` ["PW?"]

    it "asks once for a whole list" $ do
      let item n = PlayContainer (SourceId 10) (ContainerId n)
      ((_, cmds), sent) <- withAmp (replying (poweredAmp On)) $ \conn ->
        withFakeDevice (Just conn) replyTo (doing (playAll [item "a", item "b"]))
      sent `shouldBe` ["PW?"]
      map commandPath cmds `shouldBe` ["browse/add_to_queue", "browse/add_to_queue"]

    it "plays even when the amplifier does not answer" $ do
      ((_, cmds), sent) <- withAmp (replying (const "")) $ \conn ->
        withFakeDevice (Just conn) replyTo (doing play)
      sent `shouldBe` ["PW?"]
      map commandPath cmds `shouldBe` ["player/set_play_state"]
 where
  noisy = \case
    "PW?" -> "MV45\rSITUNER\rPWON\r"
    _ -> ""
  hangUp _ _ = pure ()
  -- Take the command, then hang up without an answer.
  hangUpOnCommand _ sock = void (recv sock 1024)
  lost = \case
    ConnectionLost -> True
    _ -> False
  tooLong = \case
    LineTooLong -> True
    _ -> False
