module Heos.ReconnectSpec (spec) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (async, concurrently_, race_, wait, withAsync)
import Control.Concurrent.STM (atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (ErrorCall (..), IOException, bracket, finally, throwIO, try)
import Control.Monad (forever, void, when)
import Control.Retry (constantDelay, exponentialBackoff)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import GHC.Clock (getMonotonicTime)
import Heos.App (runApp)
import Heos.Error (AvrError (..), CommandError (..), ConnectionError (..), DiscoveryError (..))
import Heos.FakeAmp (ampParams, poweredAmp, replying)
import Heos.FakeDevice (about, answeringWith, bounded, commandPath, commandQuery, complaints, failReply, fixture, freePort, holding, loopback, messageReply, playerInfoLine, playersLine)
import Heos.FakeDevice qualified as Fake
import Heos.Internal (AvrCommand (GetPower), AvrParams (..), Catalogue (..), Command (..), DeviceEnv (..), DeviceParams (..), DeviceState (..), HeosParams (..), LiveState (..), reconnecting, sendAvrCommand, sendCommand, withAvr, withSupervised)
import Heos.Logger (Logger, Severity (..), capturing)
import Heos.Operations (askVolume, getPower, turnOff)
import Heos.Types (OnOff (..), PlayerId (..))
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
  unsafeFdSocket,
 )
import System.IO.Error (eofErrorType, isEOFError, mkIOError)
import System.Posix.Resource (Resource (ResourceOpenFiles), ResourceLimit (..), ResourceLimits (..), getResourceLimit, setResourceLimit)
import Test.Hspec

-- These tests go through real TCP on the loopback interface, because the
-- thing under test is what happens around 'withConnection': a refused
-- connect, a closed socket, a fresh connection after that. A socket pair
-- can't do any of this.
--
-- Since stage 23 moved into Device, every connection also runs the
-- start-up sequence and opens the telnet line, so the fake device here
-- answers the start-up queries and a fake amplifier accepts telnet.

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

-- A HEOS device on a port picked by the OS, with the amplifier beside it.
-- Hands the parameters to reach both and the listening socket.
withDevice :: (DeviceParams -> Socket -> IO a) -> IO a
withDevice k = withAmp $ \amp -> withDeviceOn defaultPort $ \port srv -> k (paramsFor port amp) srv

-- Parameters for a device on these ports. The tests check that the next
-- attempt happens, not how long it waits, hence the 10 ms policy.
paramsFor :: PortNumber -> PortNumber -> DeviceParams
paramsFor port amp = DeviceParams{heos = heosParamsFor port, avr = Just AvrParams{port = amp, requestTimeout = 0.2, reopenDelay = 0.02, maxLineLength = 1024, chunkLength = 256, logger = mempty}}

-- Change the HEOS side of the parameters. (A record update on `heos` is
-- ambiguous: Device has a field of that name too.)
withHeos :: (HeosParams -> HeosParams) -> DeviceParams -> DeviceParams
withHeos f DeviceParams{heos, avr} = DeviceParams{heos = f heos, avr}

heosParamsFor :: PortNumber -> HeosParams
heosParamsFor port =
  HeosParams
    { playerName = Nothing
    , commandTimeout = 1
    , heartbeatDelay = 3600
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
-- Takes the player that is asked about, "pid=1".
startUp :: IO (ByteString -> [(ByteString, ByteString)])
startUp = do
  sources <- fixture "get_music_sources.json"
  criteria <- fixture "search_criteria.json"
  nowPlaying <- fixture "now_playing.json"
  pure $ \player ->
    [ ("player/get_players", playersLine)
    , ("player/get_player_info", playerInfoLine)
    , ("browse/get_music_sources", sources)
    , ("browse/get_search_criteria", criteria)
    , ("player/get_now_playing_media", about player nowPlaying)
    , ("player/get_volume", messageReply "player/get_volume" (player <> "&level=15"))
    , ("player/get_mute", messageReply "player/get_mute" (player <> "&state=off"))
    , ("player/get_play_state", messageReply "player/get_play_state" (player <> "&state=play"))
    , ("player/get_play_mode", messageReply "player/get_play_mode" (player <> "&repeat=off&shuffle=off"))
    ]

-- The device as the tests here want it: the start-up replies, the given
-- way with the rest, anything else echoed. An empty reply is silence:
-- nothing is sent. The table comes first, so it can override start-up.
deviceThat :: [(ByteString, ByteString)] -> IO (ByteString -> ByteString)
deviceThat table = (\known line -> Fake.scripted (table <> known (askedAbout line)) line) <$> startUp
 where
  askedAbout = BC.takeWhile (/= '&') . commandQuery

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

-- The parameters with the HEOS side logging to this logger. The telnet
-- parameters have a `logger` too, so the update names a second field that
-- only the HEOS side has: that is what tells GHC which record this is.
loggingTo :: Logger -> DeviceParams -> DeviceParams
loggingTo spy = withHeos (\h -> h{logger = spy, heartbeatDelay = h.heartbeatDelay})

-- What was logged at Info or above: what the daemon reports at the
-- default level, HEOS commands included.
reports :: [(Severity, String)] -> [String]
reports entries = [msg | (sev, msg) <- entries, sev >= Info]

-- Connects to 0.0.0.0, a device that lists these players (name, address),
-- and switches the power off. Returns how that went, what was logged and the
-- lines the amplifier received.
powerWith :: Maybe Text -> [(ByteString, ByteString)] -> IO (Either AvrError (), String, [ByteString])
powerWith playerName players = powerWithLater playerName players players

-- The same device, when from the second time on it lists other players.
powerWithLater :: Maybe Text -> [(ByteString, ByteString)] -> [(ByteString, ByteString)] -> IO (Either AvrError (), String, [ByteString])
powerWithLater playerName players later = do
  (spy, entries) <- capturing
  seen <- newTVarIO []
  done <- withAmpThat (const (replying (poweredAmp On) seen)) $ \amp ->
    withDeviceOn defaultPort $ \port srv -> do
      others <- deviceThat [("player/get_players", listing later)]
      let reply line = if "get_players?SEQUENCE=0" `BS.isInfixOf` line then listing players else others line
      device <- async (serveWith reply srv)
      let params =
            DeviceParams
              { heos = (heosParamsFor port){playerName, logger = spy}
              , avr = Just AvrParams{port = amp, requestTimeout = 0.2, reopenDelay = 0.02, maxLineLength = 1024, chunkLength = 256, logger = spy}
              }
      done <- try . bounded $ reconnecting params (pure (tupleToHostAddress (0, 0, 0, 0))) (`runApp` turnOff)
      done <$ wait device
  (done,,) . unlines . map snd <$> entries <*> (reverse <$> readTVarIO seen)
 where
  listing ps = "{\"heos\": {\"command\": \"player/get_players\", \"result\": \"success\", \"message\": \"\"}, \"payload\": [" <> BS.intercalate ", " (zipWith player [1 :: Int ..] ps) <> "]}\r\n"
  player n (name, ip) = "{\"name\": \"" <> name <> "\", \"pid\": " <> BC.pack (show n) <> ", \"model\": \"HEOS 1\", \"version\": \"3.139.173\", \"ip\": \"" <> ip <> "\", \"network\": \"wifi\", \"lineout\": 0, \"serial\": \"ABCD012345678\"}"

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

  -- The amplifier hangs up on telnet: the music does not care. The action
  -- goes on over the same HEOS connection, and the telnet line opens
  -- again by itself. The first session ends once the action runs; the
  -- sessions after it answer.
  it "keeps the HEOS connection when the telnet line drops, and opens the line again" $ do
    running <- newEmptyMVar
    seen <- newTVarIO []
    withAmpThat (\n sock -> if n == 1 then readMVar running else replying (poweredAmp On) seen sock) $ \amp ->
      withDeviceOn defaultPort $ \port srv -> do
        (start, runs) <- counting
        device <- async (serve srv)
        power <- bounded $ reconnecting (paramsFor port amp) (pure loopback) $ \dev -> do
          _ <- start
          putMVar running ()
          let untilBack = try @AvrError (runApp dev getPower) >>= either (const (threadDelay 10000 >> untilBack)) pure
          untilBack
        power `shouldBe` On
        runs >>= (`shouldBe` 1)
        wait device

  -- A line that had been working is called again at once: ten seconds
  -- without power would be ten seconds of "cannot switch it off".
  it "opens a telnet line that had been working again without waiting" $ do
    seen <- newTVarIO []
    withAmpThat (\n sock -> if n == 1 then threadDelay 1200000 else replying (poweredAmp On) seen sock) $ \amp -> do
      power <- bounded . withAvr (Just (ampParams amp){reopenDelay = 1}) loopback $ \line -> do
        threadDelay 1400000
        traverse (\l -> try @AvrError (runApp l (sendAvrCommand GetPower))) line
      power `shouldBe` Just (Right On)

  -- An amplifier that hangs up on every call is not called in a tight loop.
  it "waits before it calls again an amplifier that hangs up at once" $ do
    calls <- newTVarIO (0 :: Int)
    withAmpThat (\_ _ -> atomically (modifyTVar' calls (+ 1))) $ \amp -> do
      _ <- bounded . withAvr (Just (ampParams amp){reopenDelay = 0.2}) loopback $ \_ -> threadDelay 500000
      readTVarIO calls >>= (`shouldSatisfy` (<= 3))

  -- Out of file descriptors for a moment: that costs power, not the music.
  -- The limit is the first free number, so nothing new opens and what is
  -- open goes on working. Not 0: then poll fails too, GHC's timers stop with
  -- it, and the test hangs.
  it "survives a telnet socket that cannot be created" $ do
    port <- freePort
    (spy, seen) <- capturing
    limits <- getResourceLimit ResourceOpenFiles
    let noFiles = do
          free <- bracket (socket AF_INET Stream defaultProtocol) close unsafeFdSocket
          setResourceLimit ResourceOpenFiles limits{softLimit = ResourceLimit (fromIntegral free)}
        restored = setResourceLimit ResourceOpenFiles limits
        -- The line may have held a socket at that moment, and given its
        -- number back since: then once more.
        untilRefused = do
          (noFiles >> threadDelay 100000) `finally` restored
          refused <- any (isInfixOf "Too many open files" . snd) <$> seen
          if refused then pure True else untilRefused
    done <- bounded . withAvr (Just (ampParams port){reopenDelay = 0.02, logger = spy}) loopback $ const untilRefused
    done `shouldBe` True

  -- Connected to the bedroom, told to use the kitchen: power is the
  -- kitchen's. Both are this computer: the bedroom is reached as 0.0.0.0,
  -- the kitchen is 127.0.0.1, and the log tells which one was called.
  it "sends power to the chosen player, not to the device it is connected to" $ do
    (done, called, seen) <- powerWith (Just "Kitchen") [("Bedroom", "0.0.0.0"), ("Kitchen", "127.0.0.1")]
    done `shouldBe` Right ()
    called `shouldSatisfy` isInfixOf "connected to 127.0.0.1:"
    seen `shouldBe` ["PWSTANDBY"]

  it "sends power to the device it is connected to when the player's address is unreadable" $ do
    (done, called, seen) <- powerWith Nothing [("Bedroom", "")]
    done `shouldBe` Right ()
    called `shouldSatisfy` isInfixOf "connected to 0.0.0.0:"
    seen `shouldBe` ["PWSTANDBY"]

  -- Connected to the bedroom, told to use the kitchen, and nobody says where
  -- the kitchen is. The only address left is the bedroom's: no power then.
  it "sends power nowhere when the chosen player is one of several and has no address, and says why" $ do
    (done, said, seen) <- powerWith (Just "Kitchen") [("Bedroom", "0.0.0.0"), ("Kitchen", "")]
    done `shouldBe` Left AvrDisabled
    said `shouldSatisfy` isInfixOf "No power control: the device does not say the address of Kitchen"
    seen `shouldBe` []

  -- The kitchen has been unplugged meanwhile, and the bedroom is alone on
  -- the list. That does not make it the kitchen.
  it "sends power nowhere when the chosen player has no address and is gone a moment later" $ do
    (done, _, seen) <- powerWithLater (Just "Kitchen") [("Bedroom", ""), ("Kitchen", "")] [("Bedroom", "")]
    done `shouldBe` Left AvrDisabled
    seen `shouldBe` []

  -- Stage 34a: the telnet port refuses, HEOS is fine. The link comes up
  -- without the telnet line instead of failing as a whole: the action
  -- runs once, on the first connection, and only power is not available.
  it "comes up without the telnet line when the telnet port is closed" $
    withDeviceOn defaultPort $ \port srv -> do
      amp <- freePort
      (start, runs) <- counting
      device <- async (serve srv)
      power <- bounded $ reconnecting (paramsFor port amp) (pure loopback) $ \dev -> start >> try (runApp dev getPower)
      power `shouldBe` Left AvrUnavailable
      runs >>= (`shouldBe` 1)
      wait device

  -- "avr: false" in the config: the parameters carry no telnet side at
  -- all, so there is no port to call. The link comes up on HEOS alone,
  -- with no amplifier in the device.
  it "comes up without the telnet line when it is switched off" $
    withDeviceOn defaultPort $ \port srv -> do
      device <- async (serve srv)
      let off = DeviceParams{heos = heosParamsFor port, avr = Nothing}
      telnet <- bounded $ reconnecting off (pure loopback) $ \dev -> pure (isJust dev.avr)
      telnet `shouldBe` False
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
      result <- bounded $ reconnecting (withHeos (\h -> h{commandTimeout = 0.2}) params) (pure loopback) (\_ -> start)
      result `shouldBe` 1
      wait device

  -- One source that does not tell how to search it: the device still
  -- comes up, and the log says which source is left without search.
  it "comes up when a source refuses to list its search criteria" $
    withDevice $ \params srv -> do
      (spy, seen) <- capturing
      refusing <- deviceThat [("browse/get_search_criteria", failReply "browse/get_search_criteria" "eid=3&text=Command could not be executed")]
      device <- async (serveWith refusing srv)
      criteria <- bounded $ reconnecting (loggingTo spy params) (pure loopback) (\dev -> (.catalogue.criteria) <$> readTVarIO dev.state)
      concat criteria `shouldBe` []
      length criteria `shouldSatisfy` (> 0)
      complaints <$> seen >>= (`shouldSatisfy` any ("Tidal" `isInfixOf`))
      wait device

  it "comes up when it cannot read the track that is playing" $
    withDevice $ \params srv -> do
      strange <- deviceThat [("player/get_now_playing_media", "{\"heos\": {\"command\": \"player/get_now_playing_media\", \"result\": \"success\", \"message\": \"pid=1\"}, \"payload\": {\"type\": \"hologram\"}}\r\n")]
      device <- async (serveWith strange srv)
      playing <- bounded $ reconnecting params (pure loopback) (\dev -> (.live.nowPlaying) <$> readTVarIO dev.state)
      playing `shouldBe` Nothing
      wait device

  it "comes up when the device refuses to name the track that is playing" $
    withDevice $ \params srv -> do
      refusing <- deviceThat [("player/get_now_playing_media", failReply "player/get_now_playing_media" "eid=4&text=Requested data not available")]
      device <- async (serveWith refusing srv)
      live <- bounded $ reconnecting params (pure loopback) (\dev -> (.live) <$> readTVarIO dev.state)
      live.nowPlaying `shouldBe` Nothing
      live.volume `shouldBe` 15
      wait device

  -- The device is switched off at the wall: its address does not refuse,
  -- it is silent. 192.0.2.1 is set aside for examples, nobody is there.
  -- Left to the system, one attempt would take over a minute.
  it "gives up soon on an address that does not answer, and tries the next" $
    withDevice $ \params srv -> do
      (findAddr, asked) <- scripted [Right (tupleToHostAddress (192, 0, 2, 1)), Right loopback]
      device <- async (serve srv)
      began <- getMonotonicTime
      result <- bounded $ reconnecting (withHeos (\h -> h{commandTimeout = 0.2}) params) findAddr (\_ -> pure True)
      ended <- getMonotonicTime
      result `shouldBe` True
      when (ended - began < 0.2) $ pendingWith "this network refuses 192.0.2.1 at once, so nothing had to be waited for"
      asked >>= (`shouldBe` 2)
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
      _ <- bounded $ reconnecting (withHeos (\h -> h{commandTimeout = 0.2}) (loggingTo spy params)) (pure loopback) (\_ -> pure ())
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
  -- it. set_volume is the silent one: it is not part of start-up.
  it "lets a command timeout through instead of reconnecting" $
    withDevice $ \params srv -> do
      (start, runs) <- counting
      silentVolume <- deviceThat [("player/set_volume", "")]
      let params' = withHeos (\h -> h{commandTimeout = 0.1}) params
      withAsync (forever (serveWith silentVolume srv)) $ \_ -> do
        bounded (reconnecting params' (pure loopback) (\dev -> start >> runApp dev.heos (sendCommand (SetVolume (PlayerId 1) 5))))
          `shouldThrow` (== NoReply)
        runs >>= (`shouldBe` 1)

  -- Asked how loud it is, the device takes too long. Asked again, it says
  -- 45 and then 5: one of them is the late one, and nothing tells which. The
  -- start-up is commands 0 to 21, so the two questions are 22 and 23.
  it "reconnects when it cannot tell whose reply has come" $
    withDevice $ \params srv -> do
      (start, _) <- counting
      let told level = messageReply "player/get_volume" ("pid=1&level=" <> level)
          asked n line = commandPath line == "player/get_volume" && ("SEQUENCE=" <> n) `BS.isSuffixOf` line
      well <- echoing
      let late line
            | asked "22" line = ""
            | asked "23" line = told "45" <> told "5"
            | otherwise = well line
      device <- async (serveWith late srv >> serve srv)
      result <- bounded $ reconnecting (withHeos (\h -> h{commandTimeout = 0.2}) params) (pure loopback) $ \dev -> do
        n <- start
        _ <- try @CommandError (runApp dev askVolume)
        (n,) <$> runApp dev askVolume
      result `shouldBe` (2, 15)
      wait device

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
      let params' = withHeos (\h -> h{heartbeatDelay = 0.2}) params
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
