-- | A stand-in for the receiver on the far end of a socket. Answers every
--   command with a success reply that echoes the command's path and query,
--   SEQUENCE included, the way the real device does; so 'ownerOf' finds the
--   right command and the connection code can't tell it from a real one.
module Heos.FakeDevice (
  answering,
  answeringWith,
  replyTo,
  scripted,
  numbered,
  messageReply,
  failReply,
  playersLine,
  playerInfoLine,
  fixture,
  ourFixture,
  about,
  catalogueReplies,
  commandPath,
  commandQuery,
  withFakeDevice,
  withFakeDeviceAfter,
  connected,
  connectedAs,
  doing,
  queueSettles,
  cachedState,
  withCatalogue,
  withLiveState,
  withLive,
  sent,
  dropSeq,
  emptySearch,
  eventLine,
  complaints,
  loopback,
  freePort,
  bounded,
  holding,
  accept,
  silent,
) where

import Control.Concurrent (newMVar, putMVar, threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (IOException, bracket, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Retry (constantDelay)
import Data.Aeson (FromJSON, eitherDecodeFileStrict)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Foreign.Marshal.Alloc (allocaBytes)
import Heos.App (runApp)
import Heos.Internal (AvrEnv, Catalogue (..), DeviceEnv (..), DeviceM, DeviceState (..), Envelope, HeosEnv (..), HeosParams (..), HeosSockets (..), HeosState (..), LiveState (..), decodePayload, emptyPending, feedChunk, interruptibly, newEnv, recv, sendAll, serving)
import Heos.Logger (Severity (..))
import Heos.Types (MusicSource (..), Network (..), OnOff (..), PlayState (..), Player (..), PlayerId (..), RepeatMode (..), SourceId (..))
import Network.Socket (
  Family (AF_INET, AF_UNIX),
  HostAddress,
  PortNumber,
  SockAddr (SockAddrInet),
  Socket,
  SocketType (Stream),
  bind,
  close,
  defaultPort,
  defaultProtocol,
  getSocketName,
  socket,
  socketPair,
  tupleToHostAddress,
 )
import Network.Socket qualified as S
import System.FilePath ((</>))
import System.Timeout (timeout)

lineEnd :: ByteString
lineEnd = "\r\n"

-- | Read commands and answer each one with the echo reply until the other
--   side hangs up. Every command line is handed to the callback first, so a
--   test can log it.
answering :: (ByteString -> IO ()) -> Socket -> IO ()
answering = answeringWith replyTo

-- | 'answering' with the reply chosen by the test: the function gets the
--   command line and returns the whole reply line, "\r\n" included.
answeringWith :: (ByteString -> ByteString) -> (ByteString -> IO ()) -> Socket -> IO ()
answeringWith reply record = answeringThen (pure . reply) record (const (pure ()))

-- 'answeringWith', and after each reply went out the last callback runs
-- with the command line: the place for what the device does next.
answeringThen :: (ByteString -> IO ByteString) -> (ByteString -> IO ()) -> (ByteString -> IO ()) -> Socket -> IO ()
answeringThen reply record after sock = go emptyPending
 where
  go pending = do
    chunk <- recv sock 4096
    unless (BS.null chunk) $ do
      let (complete, pending') = feedChunk lineEnd pending chunk
      forM_ complete $ \line -> do
        record line
        reply line >>= sendAll sock
        after line
      go pending'

-- | The echo reply: success, with the command's own query as the message.
replyTo :: ByteString -> ByteString
replyTo line =
  "{\"heos\": {\"command\": \"" <> commandPath line <> "\", \"result\": \"success\", \"message\": \"" <> commandQuery line <> "\"}}\r\n"

-- | The recorded reply with the SEQUENCE of this command, as the device
--   sends it: it copies the arguments of the request into the message.
--   (The recordings were made without one.)
numbered :: ByteString -> ByteString -> ByteString
numbered line reply = start <> message <> "&" <> number <> rest
 where
  (start, after) = let (a, b) = BS.breakSubstring opening reply in (a <> opening, BS.drop (BS.length opening) b)
  (message, rest) = BC.break (== '"') after
  number = snd (BS.breakSubstring "SEQUENCE=" line)
  opening = "\"message\": \""

-- | Answer from a table by command path; anything else gets the echo reply.
scripted :: [(ByteString, ByteString)] -> ByteString -> ByteString
scripted table line = fromMaybe (replyTo line) (lookup (commandPath line) table)

-- | A success reply whose message carries the given query, the way
--   get_volume and get_play_state answer.
messageReply :: ByteString -> ByteString -> ByteString
messageReply path msg =
  "{\"heos\": {\"command\": \"" <> path <> "\", \"result\": \"success\", \"message\": \"" <> msg <> "\"}}\r\n"

-- | A fail reply with the given error message, the way the device refuses
--   a command: @eid=14&text=cannot play@.
failReply :: ByteString -> ByteString -> ByteString
failReply path msg =
  "{\"heos\": {\"command\": \"" <> path <> "\", \"result\": \"fail\", \"message\": \"" <> msg <> "\"}}\r\n"

-- | The one player of the fake device, pid 1, as the device spells it. Its
--   address is the loopback one, where the fake amplifier listens.
playerJson :: ByteString
playerJson =
  "{\"name\": \"Marantz MODEL 60n\", \"pid\": 1, \"model\": \"Marantz MODEL 60n\", \"version\": \"3.139.173\", \"ip\": \"127.0.0.1\", \"network\": \"wifi\", \"lineout\": 0, \"serial\": \"ABCD012345678\"}"

-- | A get_players reply with one player, pid 1: what 'withConnection' needs
--   to find its player. Fits any test that sends its commands to pid 1.
playersLine :: ByteString
playersLine =
  "{\"heos\": {\"command\": \"player/get_players\", \"result\": \"success\", \"message\": \"\"}, \"payload\": [" <> playerJson <> "]}\r\n"

-- | A get_player_info reply about that same player.
playerInfoLine :: ByteString
playerInfoLine =
  "{\"heos\": {\"command\": \"player/get_player_info\", \"result\": \"success\", \"message\": \"pid=1\"}, \"payload\": " <> playerJson <> "}\r\n"

-- | A recorded reply as one wire line. The files are pretty-printed; only
--   "\r\n" ends a line on the wire, so stray "\r" must go.
fixture :: FilePath -> IO ByteString
fixture file = (<> "\r\n") . BC.filter (/= '\r') <$> BS.readFile ("test/fixtures/responses" </> file)

-- | A recorded reply, as if it were about this player. The recordings are
--   about the real one: in @about "pid=2"@, "pid=-1245882071" becomes "pid=2".
about :: ByteString -> ByteString -> ByteString
about player reply = if BS.null rest then reply else start <> player <> BS.drop (BS.length recordedOne) rest
 where
  (start, rest) = BS.breakSubstring recordedOne reply
  recordedOne = "pid=-1245882071"

-- | A recorded reply about the player of the fake device, pid 1.
ourFixture :: FilePath -> IO ByteString
ourFixture = fmap (about "pid=1") . fixture

-- | What a device answers when it is asked anew what it is: its player, its
--   sources, and how each of them can be searched, as given here.
catalogueReplies :: ByteString -> IO [(ByteString, ByteString)]
catalogueReplies criteria = do
  sources <- fixture "get_music_sources.json"
  pure [("player/get_players", playersLine), ("browse/get_music_sources", sources), ("browse/get_search_criteria", criteria)]

-- | "heos://player/get_volume?pid=1&SEQUENCE=3" -> "player/get_volume"
commandPath :: ByteString -> ByteString
commandPath = fst . splitUrl

-- | "heos://player/get_volume?pid=1&SEQUENCE=3" -> "pid=1&SEQUENCE=3"
commandQuery :: ByteString -> ByteString
commandQuery = snd . splitUrl

-- "heos://player/set_volume?pid=1&level=10&SEQUENCE=3" -> Just 10
levelOf :: ByteString -> Maybe Int
levelOf line
  | commandPath line == "player/set_volume" = fst <$> BC.readInt (BS.drop 6 (snd (BS.breakSubstring "level=" line)))
  | otherwise = Nothing

splitUrl :: ByteString -> (ByteString, ByteString)
splitUrl line = (path, BS.drop 1 rest)
 where
  body = fromMaybe line (BS.stripPrefix "heos://" line)
  (path, rest) = BC.break (== '?') body

-- | A HEOS connection over sockets the test already holds, the way
--   'withConnection' runs it once its own are open: the shared cells, a
--   reader and a heartbeat per socket, and the action beside them. Nobody
--   has asked the device who its player is yet: that is 'savePlayer''s job.
connected :: HeosParams -> HeosSockets -> (HeosEnv -> IO a) -> IO a
connected params sockets act = do
  env <- newEnv params sockets
  runApp env (serving (liftIO (act env)))

-- | 'connected' with the player set by hand, for everything that is not
--   about finding it: @connectedAs (PlayerId 1) params sockets act@.
connectedAs :: PlayerId -> HeosParams -> HeosSockets -> (HeosEnv -> IO a) -> IO a
connectedAs pid params sockets act =
  connected params sockets $ \env -> putMVar env.state.player player >> act env
 where
  player = Player{name = "Marantz MODEL 60n", pid, model = "Marantz MODEL 60n", version = "3.139.173", ip = Just "127.0.0.1", network = WiFi, lineout = Just 0, serial = Just "ABCD012345678"}

-- | The operations run in 'DeviceM'; the fakes hand out the device itself.
--   This runs operations on it: @withLive replyTo (doing (setVolume 7))@.
doing :: DeviceM a -> DeviceEnv -> IO a
doing = flip runApp

-- | A whole device over the fake: the HEOS connection runs for real
--   ('connectedAs' over socket pairs) to a device answering with `reply`,
--   the catalogue is the recorded one, the live state is 'cachedState', and
--   the telnet line is whatever the test passes. The player is pid 1, set
--   by hand. Returns the action's result and the commands the device saw on
--   the commands socket, in order.
withFakeDevice :: Maybe AvrEnv -> (ByteString -> ByteString) -> (DeviceEnv -> IO a) -> IO (a, [ByteString])
withFakeDevice = withFakeDeviceAfter queueSettles

-- | What the real device does after a command that changed the queue: it
--   says success at once and, when the queue is really in place, sends
--   player_queue_changed. Here the event follows the reply directly.
--
--   "Replace and play" (aid=4) starts the music as well, so the device
--   then reports the old track stopped and the new one playing, in that
--   order, as measured on the amplifier.
queueSettles :: (ByteString -> IO ()) -> ByteString -> IO ()
queueSettles sendEvent line
  | commandPath line == "browse/add_to_queue" = do
      when replaces $ sendEvent (eventLine "player_state_changed" "pid=1&state=stop")
      sendEvent (eventLine "player_queue_changed" "pid=1")
      when replaces $ sendEvent (eventLine "player_state_changed" "pid=1&state=play")
  | otherwise = pure ()
 where
  replaces = "aid=4" `BS.isInfixOf` line

-- | 'withFakeDevice' with the device's afterthoughts chosen by the test:
--   the callback runs after each reply, with a way to send an event line
--   and the command just answered. @\\_ _ -> pure ()@ is a device that
--   never says its queue changed.
withFakeDeviceAfter :: ((ByteString -> IO ()) -> ByteString -> IO ()) -> Maybe AvrEnv -> (ByteString -> ByteString) -> (DeviceEnv -> IO a) -> IO (a, [ByteString])
withFakeDeviceAfter after avr reply act =
  withPair $ \(ourEvents, devEvents) ->
    withPair $ \(ourCommands, devCommands) -> do
      seen <- newTVarIO []
      catalogue <- recordedCatalogue
      state <- newTVarIO DeviceState{catalogue, live = cachedState}
      queueLock <- newMVar ()
      let record line = atomically (modifyTVar' seen (line :))
      withAsync (answering (const (pure ())) devEvents) $ \_ ->
        withAsync (answeringThen (replyFrom state) record (after (sendAll devEvents)) devCommands) $ \_ -> do
          let sockets = HeosSockets loopback ourEvents ourCommands
          result <- connectedAs (PlayerId 1) params sockets $ \heos ->
            act DeviceEnv{heos, avr, state, queueLock}
          commands <- reverse <$> readTVarIO seen
          pure (result, commands)
 where
  withPair = bracket (socketPair AF_UNIX Stream 0) (\(a, b) -> close a >> close b)
  -- The volume and the play state are the device's own: a command changes
  -- them, a question is answered with them. As if the event about each
  -- change came at once, the tracked state is the same. These answers carry
  -- no SEQUENCE, as on the amplifier. What the test scripts itself goes out
  -- as it is.
  replyFrom state line
    | reply line /= replyTo line = pure (reply line)
    | otherwise = do
        let told = lookup (commandPath line) changes >>= ($ line)
        live <- atomically $ do
          forM_ told $ \change -> modifyTVar' state (\s -> s{live = change s.live})
          (.live) <$> readTVar state
        pure $ case commandPath line of
          "player/get_volume" -> messageReply "player/get_volume" (dropSeq (commandQuery line) <> "&level=" <> BC.pack (show live.volume))
          "player/get_play_state" -> messageReply "player/get_play_state" (dropSeq (commandQuery line) <> "&state=" <> BC.map toLower (BC.pack (show live.playState)))
          _ -> reply line
  changes =
    [ ("player/set_volume", fmap (\n live -> live{volume = n}) . levelOf)
    , ("player/set_play_state", \line -> listToMaybe [\live -> live{playState = p} | p <- [minBound ..], ("state=" <> BC.map toLower (BC.pack (show p))) `BS.isInfixOf` line])
    ]
  params = HeosParams{playerName = Nothing, commandTimeout = 1, heartbeatDelay = 3600, maxLineLength = 64 * 1024, port = 1255, retryPolicy = constantDelay 10000, account = Nothing, address = Nothing, logger = mempty}

-- | The live state as the tracker left it in 'withFakeDevice'.
cachedState :: LiveState
cachedState = LiveState{nowPlaying = Nothing, volume = 15, muted = Off, playState = Play, repeatMode = RepeatOff, shuffle = Off}

-- | The device after the tracker re-read the catalogue: the same device,
--   its catalogue changed in place, as 'sources_changed' leaves it.
withCatalogue :: (Catalogue -> Catalogue) -> DeviceEnv -> IO DeviceEnv
withCatalogue f d = d <$ atomically (modifyTVar' d.state (\s -> s{catalogue = f s.catalogue}))

-- | The device after an event changed its live state.
withLiveState :: (LiveState -> LiveState) -> DeviceEnv -> IO DeviceEnv
withLiveState f d = d <$ atomically (modifyTVar' d.state (\s -> s{live = f s.live}))

-- What the device would have been found with: the recorded players and
-- sources, Tidal's criteria for Tidal (sid 10), none for the others.
recordedCatalogue :: IO Catalogue
recordedCatalogue = do
  player <- recorded "get_player_info.json"
  players <- recorded "get_players.json"
  sources <- recorded "get_music_sources.json"
  tidal <- recorded "search_criteria.json"
  pure Catalogue{player, players, sources, criteria = Map.fromList [(s.sid, if s.sid == SourceId 10 then tidal else []) | s <- sources], account = Nothing}

-- The payload of a recorded reply, decoded.
recorded :: (FromJSON a) => FilePath -> IO a
recorded file = do
  env <- eitherDecodeFileStrict @Envelope ("test/fixtures/responses" </> file) >>= either fail pure
  either throwIO pure (decodePayload env)

-- | 'withFakeDevice' without a telnet line: for everything that talks to
--   the HEOS side only.
withLive :: (ByteString -> ByteString) -> (DeviceEnv -> IO a) -> IO (a, [ByteString])
withLive = withFakeDevice Nothing

-- | The commands the device saw, as (path, query without SEQUENCE):
--   "heos://player/set_volume?pid=1&level=7&SEQUENCE=3" becomes
--   ("player/set_volume", "pid=1&level=7").
sent :: [ByteString] -> [(ByteString, ByteString)]
sent = map (\l -> (commandPath l, dropSeq (commandQuery l)))

-- | "pid=1&level=7&SEQUENCE=3" -> "pid=1&level=7"
dropSeq :: ByteString -> ByteString
dropSeq q = BS.intercalate "&" [p | p <- BC.split '&' q, not ("SEQUENCE=" `BS.isPrefixOf` p)]

-- | A search that went through and found nothing.
emptySearch :: ByteString
emptySearch =
  "{\"heos\": {\"command\": \"browse/search\", \"result\": \"success\", \"message\": \"sid=10&search=zzz&scid=3&returned=0&count=0\"}, \"payload\": []}\r\n"

-- | An event as the device sends it: one JSON object per line, "\r\n" at
--   the end. @eventLine "player_volume_changed" "pid=1&level=20"@.
eventLine :: ByteString -> ByteString -> ByteString
eventLine name msg =
  "{\"heos\": {\"command\": \"event/" <> name <> "\", \"message\": \"" <> msg <> "\"}}\r\n"

-- | What was logged at Warn or above. The tests do not tell a warning from
--   an error; that line is the library's to draw.
complaints :: [(Severity, String)] -> [String]
complaints entries = [msg | (sev, msg) <- entries, sev >= Warn]

loopback :: HostAddress
loopback = tupleToHostAddress (127, 0, 0, 1)

-- | A port nobody listens on: picked by the OS and released again, so a
--   connect to it is refused at once.
freePort :: IO PortNumber
freePort = bracket (socket AF_INET Stream defaultProtocol) close $ \srv -> do
  bind srv (SockAddrInet defaultPort loopback)
  getSocketName srv >>= \case
    SockAddrInet port _ -> pure port
    other -> fail ("not an IPv4 address: " <> show other)

-- | A test that waits for something that never comes would hang the suite;
--   fail it after five seconds instead. Also when it waits where a timeout
--   cannot reach it: the thread is left behind then.
bounded :: IO a -> IO a
bounded io = timeout 5000000 (interruptibly io) >>= maybe (fail "timed out after 5 s") pure

-- | Hold the socket until the other side hangs up. A side that closes with
--   something still unread hangs up with a reset, and then recv throws
--   "Connection reset by peer" instead of returning the end of the stream.
holding :: Socket -> IO ()
holding sock = void (try @IOException (recv sock 1024))

-- | 'S.accept' that ends with the test, on Windows too: see 'interruptibly'.
accept :: Socket -> IO (Socket, S.SockAddr)
accept = interruptibly . S.accept

-- | Whether nothing has come to this socket in a tenth of a second. Takes
--   nothing off the socket, so the test can go on reading from it.
silent :: Socket -> IO Bool
silent sock = threadDelay 100_000 >> allocaBytes 1 (\p -> (< 0) <$> S.recvBufNoWait sock p 1)
