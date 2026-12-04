module Heos.ReconnectSpec (spec) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (async, concurrently_, race_, wait, withAsync)
import Control.Concurrent.STM (atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (ErrorCall (..), IOException, bracket, finally, throwIO, try)
import Control.Monad (forever, void, when)
import Control.Retry (constantDelay, exponentialBackoff)
import Data.ByteString (ByteString)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import GHC.Clock (getMonotonicTime)
import Heos.Command.Heos (Command (..))
import Heos.Connection.Avr (AvrConnectionParams (..))
import Heos.Connection.Heos (sendCommand)
import Heos.Connection.Types (HeosConnectionParams (..))
import Heos.Connection.Types qualified as HeosParams
import Heos.Device (Device (..), DeviceState (..), LiveState (..), reconnecting, withSupervised)
import Heos.Error (CommandError (..), ConnectionError (..), DiscoveryError (..))
import Heos.FakeDevice (answeringWith, failReply, fixture, messageReply, playerInfoLine, playersLine)
import Heos.FakeDevice qualified as Fake
import Heos.Logger (Logger, Severity (..), capturing)
import Heos.Parameters (DeviceParams (..))
import Heos.Time (Seconds (..))
import Heos.Types (PlayerId (..))
import Network.Socket (
  Family (AF_INET),
  HostAddress,
  PortNumber,
  SockAddr (SockAddrInet),
  Socket,
  SocketOption (ReuseAddr),
  SocketType (Stream),
  accept,
  bind,
  close,
  defaultPort,
  defaultProtocol,
  getSocketName,
  listen,
  setSocketOption,
  socket,
  tupleToHostAddress,
 )
import Network.Socket.ByteString (recv)
import System.IO.Error (eofErrorType, isEOFError, mkIOError)
import System.Timeout (timeout)
import Test.Hspec

-- These tests go through real TCP on the loopback interface, because the
-- thing under test is what happens around 'withConnection': a refused
-- connect, a closed socket, a fresh connection after that. A socket pair
-- can't do any of this.
--
-- Since stage 23 moved into Device, every connection also runs the
-- start-up sequence and opens the telnet line, so the fake device here
-- answers the start-up queries and a fake amplifier accepts telnet.

loopback :: HostAddress
loopback = tupleToHostAddress (127, 0, 0, 1)

-- A listening socket on the given port (0: picked by the OS). Plays the
-- receiver: the test accepts connections on it, answers, closes them,
-- accepts again.
withDeviceOn :: PortNumber -> (PortNumber -> Socket -> IO a) -> IO a
withDeviceOn wanted k = bracket (socket AF_INET Stream defaultProtocol) close $ \srv -> do
  setSocketOption srv ReuseAddr 1
  bind srv (SockAddrInet wanted loopback)
  listen srv 5
  port <- portOf <$> getSocketName srv
  k port srv
 where
  portOf (SockAddrInet port _) = port
  portOf other = error ("not an IPv4 address: " <> show other)

-- The telnet side of the amplifier: accepts every connection and holds it
-- until the daemon hangs up. Nothing is asked of it in most tests; it
-- only has to be there, because withAvr connects on every HEOS connection.
withAmp :: (PortNumber -> IO a) -> IO a
withAmp = withAmpThat (const holding)

-- The amplifier with a say in each telnet session: the handler gets the
-- session's ordinal (from 1) and its socket, closed once the handler
-- returns, however it ends.
withAmpThat :: (Int -> Socket -> IO ()) -> (PortNumber -> IO a) -> IO a
withAmpThat handler k = withDeviceOn defaultPort $ \port srv -> do
  opened <- newTVarIO (0 :: Int)
  let serveOne = do
        (sock, _) <- accept srv
        n <- atomically (modifyTVar' opened (+ 1) >> readTVar opened)
        forkIO (void (try @IOException (handler n sock)) `finally` close sock)
  withAsync (forever serveOne) $ \_ -> k port

-- Hold the telnet socket until the daemon hangs up.
holding :: Socket -> IO ()
holding sock = void (recv sock 1024)

-- A HEOS device on a port picked by the OS, with the amplifier beside it.
-- Hands the parameters to reach both and the listening socket.
withDevice :: (DeviceParams -> Socket -> IO a) -> IO a
withDevice k = withAmp $ \amp -> withDeviceOn defaultPort $ \port srv -> k (paramsFor port amp) srv

-- A port nobody listens on: picked by the OS and released again, so a
-- connect to it is refused at once. (A bound socket that does not listen
-- would not do: macOS drops the connect instead of refusing it.)
freePort :: IO PortNumber
freePort = withDeviceOn defaultPort (\port _ -> pure port)

-- Parameters for a device on these ports. The tests check that the next
-- attempt happens, not how long it waits, hence the 10 ms policy.
paramsFor :: PortNumber -> PortNumber -> DeviceParams
paramsFor port amp = DeviceParams{heos = heosParamsFor port, avr = AvrConnectionParams{port = amp, requestTimeout = Seconds 0.2, maxLineLength = 1024, chunkLength = 256, logger = mempty}}

-- Change the HEOS side of the parameters. (A record update on `heos` is
-- ambiguous: Device has a field of that name too.)
withHeos :: (HeosConnectionParams -> HeosConnectionParams) -> DeviceParams -> DeviceParams
withHeos f DeviceParams{heos, avr} = DeviceParams{heos = f heos, avr}

heosParamsFor :: PortNumber -> HeosConnectionParams
heosParamsFor port =
  HeosConnectionParams
    { commandTimeout = Seconds 1
    , heartbeatDelay = Seconds 3600
    , maxLineLength = 64 * 1024
    , port
    , retryPolicy = constantDelay 10000
    , account = Nothing
    , address = Nothing
    , logger = mempty
    }

-- The daemon opens two sockets per connection. Accept both and hand them
-- to the continuation; both are closed when it returns.
withBoth :: Socket -> (Socket -> Socket -> IO a) -> IO a
withBoth srv k =
  bracket (fst <$> accept srv) close $ \a ->
    bracket (fst <$> accept srv) close $ \b -> k a b

-- Answer every command on both sockets until the daemon hangs up.
answerBoth :: (ByteString -> ByteString) -> Socket -> Socket -> IO ()
answerBoth reply = answerLanes reply reply

-- One reply function per lane: the events socket is the one the daemon
-- opens first, so it is the one accepted first. A lane the daemon tears
-- down with a reply still unread comes back as a reset on this side; that
-- is the daemon's business, not a reason for the device to stop serving
-- the other lane, so each lane swallows its own IOException.
answerLanes :: (ByteString -> ByteString) -> (ByteString -> ByteString) -> Socket -> Socket -> IO ()
answerLanes replyEvents replyCommands a b = answer replyEvents a `concurrently_` answer replyCommands b
 where
  answer reply sock = void (try @IOException (answeringWith reply (const (pure ())) sock))

-- The recorded replies to the start-up queries. initialize runs on every
-- connection before the action does, so every device here must answer
-- them: one player (pid 1), the recorded sources and criteria, a track.
startUp :: IO [(ByteString, ByteString)]
startUp = do
  sources <- fixture "get_music_sources.json"
  criteria <- fixture "search_criteria.json"
  nowPlaying <- fixture "now_playing.json"
  pure
    [ ("player/get_players", playersLine)
    , ("player/get_player_info", playerInfoLine)
    , ("browse/get_music_sources", sources)
    , ("browse/get_search_criteria", criteria)
    , ("player/get_now_playing_media", nowPlaying)
    , ("player/get_volume", messageReply "player/get_volume" "pid=1&level=15")
    , ("player/get_mute", messageReply "player/get_mute" "pid=1&state=off")
    , ("player/get_play_state", messageReply "player/get_play_state" "pid=1&state=play")
    ]

-- The device as the tests here want it: the start-up replies, the given
-- way with the rest, anything else echoed. An empty reply is silence:
-- nothing is sent. The table comes first, so it can override start-up.
deviceThat :: [(ByteString, ByteString)] -> IO (ByteString -> ByteString)
deviceThat table = Fake.scripted . (table <>) <$> startUp

-- The well-behaved device.
echoing :: IO (ByteString -> ByteString)
echoing = deviceThat []

-- Accept one connection (both sockets) and answer until the daemon hangs up.
serve :: Socket -> IO ()
serve srv = echoing >>= (`serveWith` srv)

serveWith :: (ByteString -> ByteString) -> Socket -> IO ()
serveWith reply = serveLanes reply reply

serveLanes :: (ByteString -> ByteString) -> (ByteString -> ByteString) -> Socket -> IO ()
serveLanes replyEvents replyCommands srv = withBoth srv (answerLanes replyEvents replyCommands)

-- A reconnect loop that never finds its way out would hang the suite.
bounded :: IO a -> IO a
bounded io = timeout 5000000 io >>= maybe (fail "timed out after 5 s") pure

-- An address source that answers from a script, one answer per call, and
-- keeps answering the last one. Left is a search that found nothing. Also
-- reports how many times it was asked.
scripted :: [Either DiscoveryError HostAddress] -> IO (IO HostAddress, IO Int)
scripted script = do
  calls <- newTVarIO (0 :: Int)
  let next = do
        n <- atomically $ readTVar calls <* modifyTVar' calls (+ 1)
        either throwIO pure (script !! min n (length script - 1))
  pure (next, readTVarIO calls)

-- An action that counts its starts and returns the count. Being started
-- again is what a reconnect looks like from inside the action.
counting :: IO (IO Int, IO Int)
counting = do
  runs <- newTVarIO (0 :: Int)
  pure (atomically $ modifyTVar' runs (+ 1) >> readTVar runs, readTVarIO runs)

-- The parameters with the HEOS side logging to this logger. (The field
-- is named with its module: the telnet parameters have a `logger` too.)
loggingTo :: Logger -> DeviceParams -> DeviceParams
loggingTo spy = withHeos (\h -> h{HeosParams.logger = spy})

-- What was logged at Warn or above. The tests do not tell a warning from
-- an error; that line is the library's to draw.
complaints :: [(Severity, String)] -> [String]
complaints entries = [msg | (sev, msg) <- entries, sev >= Warn]

-- What was logged at Info or above: what the daemon reports at the
-- default level, HEOS commands included.
reports :: [(Severity, String)] -> [String]
reports entries = [msg | (sev, msg) <- entries, sev >= Info]

spec :: Spec
spec = reconnectingSpec >> supervisedSpec

reconnectingSpec :: Spec
reconnectingSpec = describe "reconnecting" $ do
  it "connects once and returns what the action returns" $
    withDevice $ \params srv -> do
      (findAddr, asked) <- scripted [Right loopback]
      (start, runs) <- counting
      device <- async (serve srv)
      result <- bounded $ reconnecting params findAddr (\_ -> ("run " <>) . show <$> start)
      result `shouldBe` "run 1"
      runs >>= (`shouldBe` 1)
      asked >>= (`shouldBe` 1)
      wait device

  -- Stage 33: an address in the configuration skips the search. The
  -- source of addresses here fails loudly, so a search would surface as
  -- an error nothing in reconnecting handles.
  it "connects to the configured address without searching" $
    withDevice $ \params srv -> do
      device <- async (serve srv)
      let noSearch = throwIO (ErrorCall "the search must not run")
      result <- bounded $ reconnecting (withHeos (\h -> h{address = Just loopback}) params) noSearch (\_ -> pure True)
      result `shouldBe` True
      wait device

  -- The action gets a device that went through start-up: the catalogue is
  -- filled and the live state is what the device reported.
  it "hands the action an initialized device" $
    withDevice $ \params srv -> do
      device <- async (serve srv)
      volume <- bounded $ reconnecting params (pure loopback) (\dev -> (.live.volume) <$> readTVarIO dev.state)
      volume `shouldBe` 15
      wait device

  -- The device reboots: it closes the socket, the reader sees an empty recv,
  -- the action is cancelled, and the whole attempt starts over on a new
  -- socket, start-up and action included.
  it "reconnects and restarts the action when the device closes the connection" $
    withDevice $ \params srv -> do
      (start, _) <- counting
      started <- newEmptyMVar
      well <- echoing
      device <- async $ do
        -- answer until the action is under way, then pull the plug on both
        withBoth srv $ \a b -> race_ (answerBoth well a b) (takeMVar started)
        serve srv
      result <- bounded $ reconnecting params (pure loopback) $ \_ -> do
        n <- start
        if n == 1
          then putMVar started () >> forever (threadDelay 1000000)
          else pure n
      result `shouldBe` 2
      wait device

  -- The telnet session lives and dies with the link: a telnet socket the
  -- amplifier closes is a dropped link, both connections are set up again
  -- and the action is restarted. No command is sent: the telnet reader
  -- notices the hang-up by itself. The amplifier closes the first session
  -- once the action is running; every later session it holds.
  it "reconnects when the amplifier closes the telnet socket, with no command sent" $ do
    running <- newEmptyMVar
    withAmpThat (\n sock -> if n == 1 then readMVar running else holding sock) $ \amp ->
      withDeviceOn defaultPort $ \port srv -> do
        (start, _) <- counting
        device <- async (serve srv >> serve srv)
        result <- bounded $ reconnecting (paramsFor port amp) (pure loopback) $ \_ -> do
          n <- start
          when (n == 1) (putMVar running () >> forever (threadDelay maxBound))
          pure n
        result `shouldBe` 2
        wait device

  -- Stage 34a: the telnet port refuses, HEOS is fine. The link comes up
  -- without the telnet line instead of failing as a whole: the action
  -- runs once, on the first connection, with no amplifier in the device.
  it "comes up without the telnet line when the telnet port is closed" $
    withDeviceOn defaultPort $ \port srv -> do
      amp <- freePort
      (start, runs) <- counting
      device <- async (serve srv)
      telnet <- bounded $ reconnecting (paramsFor port amp) (pure loopback) $ \dev -> start >> pure (isJust dev.avr)
      telnet `shouldBe` False
      runs >>= (`shouldBe` 1)
      wait device

  -- A device that accepts the connection but leaves a start-up query
  -- unanswered is not up yet: HEOS opens its port well before it can
  -- answer. Nothing has been handed to the action, so this is still
  -- connecting, and the daemon tries again. The sources query is the
  -- silent one here; the next connection answers everything.
  it "tries again when a start-up query goes unanswered" $
    withDevice $ \params srv -> do
      (start, _) <- counting
      mute <- deviceThat [("browse/get_music_sources", "")]
      device <- async (serveWith mute srv >> serve srv)
      result <- bounded $ reconnecting (withHeos (\h -> h{commandTimeout = Seconds 0.2}) params) (pure loopback) (\_ -> start)
      result `shouldBe` 1
      wait device

  -- The device is off: connect is refused at once. The daemon keeps trying
  -- and asks for the address before every attempt, so a device that comes
  -- up later (here: once it has been asked for twice) is found.
  it "keeps trying while connect is refused, asking for the address each time" $
    withAmp $ \amp -> do
      port <- freePort
      asked <- newTVarIO (0 :: Int)
      let findAddr = atomically (modifyTVar' asked (+ 1)) >> pure loopback
      (start, runs) <- counting
      device <- async $ do
        atomically $ readTVar asked >>= check . (>= 2)
        withDeviceOn port (const serve)
      result <- bounded $ reconnecting (paramsFor port amp) findAddr (const start)
      result `shouldBe` 1
      runs >>= (`shouldBe` 1)
      readTVarIO asked >>= (`shouldSatisfy` (>= 2))
      wait device

  -- SSDP found nothing: a failed search is as good a reason to wait and
  -- retry as a dropped connection.
  it "keeps trying while the search finds nothing" $
    withDevice $ \params srv -> do
      (findAddr, asked) <- scripted [Left NoResponse, Left NoResponse, Right loopback]
      (start, runs) <- counting
      device <- async (serve srv)
      result <- bounded $ reconnecting params findAddr (const start)
      result `shouldBe` 1
      runs >>= (`shouldBe` 1)
      asked >>= (`shouldBe` 3)
      wait device

  -- Review item 3. The retry policy doubles from 100 ms; four refused
  -- connects at start-up bring the next delay to 1.6 s. A link dropped
  -- after that must not inherit it: the attempt counter belongs to one
  -- connection, and a lost link starts over with a fresh one, so the
  -- second connection is up well within half a second of the drop.
  it "does not carry the start-up backoff into a reconnect" $
    withAmp $ \amp -> do
      port <- freePort
      asked <- newTVarIO (0 :: Int)
      listening <- newEmptyMVar
      -- The fifth address is handed over only once the device listens:
      -- otherwise the fifth connect races the bind, loses, and the test
      -- sits out one more doubled delay.
      let findAddr = do
            n <- atomically (modifyTVar' asked (+ 1) >> readTVar asked)
            when (n >= 5) (readMVar listening)
            pure loopback
          params = withHeos (\h -> h{retryPolicy = exponentialBackoff 100000}) (paramsFor port amp)
      (start, _) <- counting
      started <- newEmptyMVar
      dropped <- newEmptyMVar
      well <- echoing
      device <- async $ do
        -- four refused connects, then the device is up
        atomically $ readTVar asked >>= check . (>= 5)
        withDeviceOn port $ \_ srv -> do
          putMVar listening ()
          withBoth srv $ \a b -> race_ (answerBoth well a b) (takeMVar started)
          getMonotonicTime >>= putMVar dropped
          serve srv
      reconnectedAt <- bounded $ reconnecting params findAddr $ \_ -> do
        n <- start
        if n == 1
          then putMVar started () >> forever (threadDelay 1000000)
          else getMonotonicTime
      droppedAt <- takeMVar dropped
      (reconnectedAt - droppedAt) `shouldSatisfy` (< 0.5)
      wait device

  -- Stage 34: what the reconnect loop tells the log. A daemon that waits
  -- for its device looks exactly like one that hangs, unless every failed
  -- attempt and every dropped link leaves a line behind.
  it "has nothing to complain about when the first connection succeeds" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      device <- async (serve srv)
      _ <- bounded $ reconnecting (loggingTo spy params) (pure loopback) (\_ -> pure ())
      wait device
      complaints <$> seen `shouldReturn` []

  -- The one line a person looks for after a start: where the daemon
  -- connected and to what. Not a debug line: it must be there at the
  -- default level.
  it "reports where it connected and to which player" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      device <- async (serve srv)
      _ <- bounded $ reconnecting (loggingTo spy params) (pure loopback) (\_ -> pure ())
      wait device
      said <- reports <$> seen
      said `shouldSatisfy` any (\msg -> "127.0.0.1" `isInfixOf` msg && "Marantz MODEL 60n" `isInfixOf` msg)

  -- Every connection is reported, not only the first: after a drop the
  -- log must show that the link is back.
  it "reports the connection again after a reconnect" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      (start, _) <- counting
      started <- newEmptyMVar
      well <- echoing
      device <- async $ do
        withBoth srv $ \a b -> race_ (answerBoth well a b) (takeMVar started)
        serve srv
      _ <- bounded $ reconnecting (loggingTo spy params) (pure loopback) $ \_ -> do
        n <- start
        when (n == 1) (putMVar started () >> threadDelay 5000000)
      wait device
      said <- reports <$> seen
      length (filter ("Connected" `isPrefixOf`) said) `shouldBe` 2

  -- Every connection that came up is reported when it ends, whatever
  -- ended it: here the device drops the first, the action ends the second.
  it "reports the end of every connection that came up" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      (start, _) <- counting
      started <- newEmptyMVar
      well <- echoing
      device <- async $ do
        withBoth srv $ \a b -> race_ (answerBoth well a b) (takeMVar started)
        serve srv
      _ <- bounded $ reconnecting (loggingTo spy params) (pure loopback) $ \_ -> do
        n <- start
        when (n == 1) (putMVar started () >> threadDelay 5000000)
      wait device
      said <- reports <$> seen
      let ended = filter ("Disconnected" `isPrefixOf`) said
      length ended `shouldBe` 2
      ended `shouldSatisfy` all ("127.0.0.1" `isInfixOf`)

  -- A connect the port refused never came up: there is nothing to end.
  it "does not report the end of a connection that never came up" $
    withAmp $ \amp -> do
      (spy, seen) <- capturing
      port <- freePort
      asked <- newTVarIO (0 :: Int)
      let findAddr = atomically (modifyTVar' asked (+ 1)) >> pure loopback
      device <- async $ do
        atomically $ readTVar asked >>= check . (>= 3)
        withDeviceOn port (const serve)
      _ <- bounded $ reconnecting (loggingTo spy (paramsFor port amp)) findAddr (\_ -> pure ())
      wait device
      said <- reports <$> seen
      length (filter ("Disconnected" `isPrefixOf`) said) `shouldBe` 1

  it "complains once when the link drops" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      (start, _) <- counting
      started <- newEmptyMVar
      well <- echoing
      device <- async $ do
        withBoth srv $ \a b -> race_ (answerBoth well a b) (takeMVar started)
        serve srv
      result <- bounded $ reconnecting (loggingTo spy params) (pure loopback) $ \_ -> do
        n <- start
        if n == 1
          then putMVar started () >> forever (threadDelay 1000000)
          else pure n
      result `shouldBe` 2
      wait device
      length . complaints <$> seen `shouldReturn` 1

  it "reports the attempts that found the port closed" $
    withAmp $ \amp -> do
      (spy, seen) <- capturing
      port <- freePort
      asked <- newTVarIO (0 :: Int)
      let findAddr = atomically (modifyTVar' asked (+ 1)) >> pure loopback
      device <- async $ do
        atomically $ readTVar asked >>= check . (>= 3)
        withDeviceOn port (const serve)
      _ <- bounded $ reconnecting (loggingTo spy (paramsFor port amp)) findAddr (\_ -> pure ())
      wait device
      length . reports <$> seen >>= (`shouldSatisfy` (>= 2))

  it "reports every search that found nothing" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      (findAddr, _) <- scripted [Left NoResponse, Left NoResponse, Right loopback]
      device <- async (serve srv)
      _ <- bounded $ reconnecting (loggingTo spy params) findAddr (\_ -> pure ())
      wait device
      length . reports <$> seen >>= (`shouldSatisfy` (>= 2))

  it "reports a start-up query the device left unanswered" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      mute <- deviceThat [("browse/get_music_sources", "")]
      device <- async (serveWith mute srv >> serve srv)
      _ <- bounded $ reconnecting (withHeos (\h -> h{commandTimeout = Seconds 0.2}) (loggingTo spy params)) (pure loopback) (\_ -> pure ())
      wait device
      length . reports <$> seen >>= (`shouldSatisfy` (>= 1))

  -- Only the "device is away" exceptions are retried. A bug in the
  -- action is not a reason to reconnect; it surfaces.
  it "lets an exception that isn't about the device through" $
    withDevice $ \params srv -> do
      device <- async (serve srv)
      bounded (reconnecting params (pure loopback) (\_ -> throwIO (ErrorCall "bug in the action")))
        `shouldThrow` (\(ErrorCall msg) -> msg == "bug in the action")
      wait device

  -- Where "about the device" ends. The three tests below draw the line
  -- between a dead link, which is the connection's business and a reason
  -- to reconnect, and a failed command or a failed action, which belong
  -- to whoever issued them. The device here serves connection after
  -- connection, so a loop that should not happen shows up as a count, or
  -- as the 5 s bound, rather than as a hang.

  -- Stdin ran dry, a file was missing: an IOException from the action is
  -- the action's own problem. The link is fine, and reconnecting would only
  -- run into the same error again, forever.
  it "lets an IOException from the action through instead of reconnecting" $
    withDevice $ \params srv -> do
      (start, runs) <- counting
      withAsync (forever (serve srv)) $ \_ -> do
        bounded (reconnecting params (pure loopback) (\_ -> start >> ioError eof))
          `shouldThrow` isEOFError
        runs >>= (`shouldBe` 1)

  -- One command the device is slow to answer is not a dropped link: the
  -- heartbeat still gets through, the sockets are fine. The caller gets
  -- the timeout and decides what to do; tearing down both sockets, the
  -- telnet session and running discovery again over a slow search is not
  -- it. get_play_mode is the silent one: it is not part of start-up.
  it "lets a command timeout through instead of reconnecting" $
    withDevice $ \params srv -> do
      (start, runs) <- counting
      silentMode <- deviceThat [("player/get_play_mode", "")]
      let params' = withHeos (\h -> h{commandTimeout = Seconds 0.1}) params
      withAsync (forever (serveWith silentMode srv)) $ \_ -> do
        bounded (reconnecting params' (pure loopback) (\dev -> start >> sendCommand dev.heos (GetPlayMode (PlayerId 1))))
          `shouldThrow` (== NoReply)
        runs >>= (`shouldBe` 1)

  -- The device refuses a heartbeat (result=fail). Nobody asked for that
  -- beat but the connection itself, so the failure is the connection's: a
  -- dead link, and the daemon reconnects.
  --
  -- Only the events lane refuses, and that lane's heartbeat is the first
  -- thread 'together' starts: so it is its Refused that wins the race and
  -- escapes. Were both lanes to refuse, which exception comes out would
  -- depend on scheduling (see ConnectionSpec, "a refused heartbeat"). The
  -- beat waits 200 ms, long enough for start-up to finish first: a beat
  -- refused during start-up is retried by the policy instead, and the
  -- action would then be started on the second connection, not restarted.
  it "reconnects when the device refuses a heartbeat" $
    withDevice $ \params srv -> do
      (start, _) <- counting
      refusingBeat <- deviceThat [("system/heart_beat", failReply "system/heart_beat" "eid=12&text=System error")]
      well <- echoing
      let params' = withHeos (\h -> h{heartbeatDelay = Seconds 0.2}) params
      -- the first connection refuses the beats on its events lane; the
      -- connections after it behave
      withAsync (serveLanes refusingBeat well srv >> forever (serve srv)) $ \_ -> do
        result <- bounded $ reconnecting params' (pure loopback) $ \_ -> do
          n <- start
          if n == 1
            then forever (threadDelay 1000000)
            else pure n
        result `shouldBe` 2
 where
  eof = mkIOError eofErrorType "getLine" Nothing Nothing

-- Stage 34a: the supervisor. The server runs for the life of the process;
-- the connection is a part that comes and goes behind it. The server sees
-- none of that machinery, only the action that hands out the current
-- device: it waits a little for one, and when none comes, it says so.
supervisedSpec :: Spec
supervisedSpec = describe "withSupervised" $ do
  -- The device is off at start. The old way, nothing ran until it
  -- answered; now the server runs at once, and asking for the device
  -- gives Unavailable after the wait instead of hanging. Once the device
  -- is up, the next ask waits for the connection and gets the device,
  -- start-up done.
  it "tells the server the device is unavailable, then hands it out once it answers" $
    withAmp $ \amp -> do
      port <- freePort
      (first, volume, device) <- bounded $ withSupervised (supervised (paramsFor port amp)) $ \getDevice -> do
        first <- try @ConnectionError getDevice
        device <- async (withDeviceOn port (const serve))
        volume <- getDevice >>= volumeOf
        pure (first, volume, device)
      unavailable first `shouldBe` True
      volume `shouldBe` 15
      wait device

  -- The device drops the link under a running server and comes back with
  -- the volume at 30. The server asks again until the device it gets is
  -- the new one, and it is still the same run of the server: nothing
  -- restarted it.
  it "hands out the new device after a reconnect, without restarting the server" $
    withDevice $ \params srv -> do
      pulled <- newEmptyMVar
      well <- echoing
      louder <- deviceThat [("player/get_volume", messageReply "player/get_volume" "pid=1&level=30")]
      device <- async $ do
        withBoth srv $ \a b -> race_ (answerBoth well a b) (takeMVar pulled)
        serveWith louder srv
      (start, runs) <- counting
      volumes <- bounded $ withSupervised (supervised params) $ \getDevice -> do
        _ <- start
        first <- getDevice >>= volumeOf
        putMVar pulled ()
        let untilNew = do
              volume <- getDevice >>= volumeOf
              if volume == 30 then pure volume else threadDelay 10000 >> untilNew
        second <- untilNew
        pure (first, second)
      volumes `shouldBe` (15, 30)
      runs >>= (`shouldBe` 1)
      wait device

  -- The server is done: withSupervised hands back its result and takes
  -- the connection down with it. The device sees the hang-up, which is
  -- what lets serve return.
  it "returns the server's result and closes the connection" $
    withDevice $ \params srv -> do
      device <- async (serve srv)
      result <- bounded $ withSupervised (supervised params) $ \getDevice ->
        ("done" :: String) <$ getDevice
      result `shouldBe` "done"
      bounded (wait device)
 where
  -- An address in the parameters: no SSDP search in a test.
  supervised = withHeos (\h -> h{address = Just loopback})
  volumeOf dev = (.live.volume) <$> readTVarIO dev.state
  unavailable = \case
    Left Unavailable -> True
    _ -> False
