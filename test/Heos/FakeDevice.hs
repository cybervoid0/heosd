-- | A stand-in for the receiver on the far end of a socket. Answers every
--   command with a success reply that echoes the command's path and query,
--   SEQUENCE included, the way the real device does; so 'findBox' finds the
--   right box and the connection code can't tell it from a real one.
module Heos.FakeDevice (
  answering,
  answeringWith,
  replyTo,
  scripted,
  messageReply,
  failReply,
  playersLine,
  playerInfoLine,
  fixture,
  commandPath,
  commandQuery,
  withFakeDevice,
  cachedState,
  withCatalogue,
  withLiveState,
) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Control.Retry (constantDelay)
import Data.Aeson (FromJSON, eitherDecodeFileStrict)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Heos.Connection.Avr (AvrConnection)
import Heos.Connection.Framing (emptyPending, feedChunk)
import Heos.Connection.Heos (runConnection)
import Heos.Connection.Types (ConnectionSockets (..), HeosConnection (..))
import Heos.Device (Catalogue (..), Device (..), DeviceState (..), LiveState (..))
import Heos.Device.Parameters (HeosConnectionParams (..))
import Heos.Envelope.Heos (Envelope, decodePayload)
import Heos.Time (Seconds (..))
import Heos.Types (OnOff (..), PlayState (..), PlayerId (..), SourceId (..))
import Network.Socket (Family (AF_UNIX), Socket, SocketType (Stream), close, socketPair, tupleToHostAddress)
import Network.Socket.ByteString (recv, sendAll)
import System.FilePath ((</>))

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
answeringWith reply record sock = go emptyPending
 where
  go pending = do
    chunk <- recv sock 4096
    unless (BS.null chunk) $ do
      let (complete, pending') = feedChunk lineEnd pending chunk
      forM_ complete $ \line -> do
        record line
        sendAll sock (reply line)
      go pending'

-- | The echo reply: success, with the command's own query as the message.
replyTo :: ByteString -> ByteString
replyTo line =
  "{\"heos\": {\"command\": \"" <> commandPath line <> "\", \"result\": \"success\", \"message\": \"" <> commandQuery line <> "\"}}\r\n"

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

-- | The one player of the fake device, pid 1, as the device spells it.
playerJson :: ByteString
playerJson =
  "{\"name\": \"Marantz MODEL 60n\", \"pid\": 1, \"model\": \"Marantz MODEL 60n\", \"version\": \"3.139.173\", \"ip\": \"192.168.1.241\", \"network\": \"wifi\", \"lineout\": 0, \"serial\": \"MCQJ072400069\"}"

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

-- | "heos://player/get_volume?pid=1&SEQUENCE=3" -> "player/get_volume"
commandPath :: ByteString -> ByteString
commandPath = fst . splitUrl

-- | "heos://player/get_volume?pid=1&SEQUENCE=3" -> "pid=1&SEQUENCE=3"
commandQuery :: ByteString -> ByteString
commandQuery = snd . splitUrl

splitUrl :: ByteString -> (ByteString, ByteString)
splitUrl line = (path, BS.drop 1 rest)
 where
  body = fromMaybe line (BS.stripPrefix "heos://" line)
  (path, rest) = BC.break (== '?') body

-- | A whole 'Device' over the fake: the HEOS connection runs for real
--   ('runConnection' over socket pairs) to a device answering with `reply`,
--   the catalogue is the recorded one, the live state is 'cachedState', and
--   the telnet line is whatever the test passes. The player is pid 1, set
--   by hand. Returns the action's result and the commands the device saw on
--   the commands socket, in order.
withFakeDevice :: Maybe AvrConnection -> (ByteString -> ByteString) -> (Device -> IO a) -> IO (a, [ByteString])
withFakeDevice avr reply act =
  withPair $ \(ourEvents, devEvents) ->
    withPair $ \(ourCommands, devCommands) -> do
      seen <- newTVarIO []
      catalogue <- recordedCatalogue
      state <- newTVarIO DeviceState{catalogue, live = cachedState}
      let record line = atomically (modifyTVar' seen (line :))
      withAsync (answering (const (pure ())) devEvents) $ \_ ->
        withAsync (answeringWith reply record devCommands) $ \_ -> do
          let sockets = ConnectionSockets (tupleToHostAddress (127, 0, 0, 1)) ourEvents ourCommands
          result <- runConnection params sockets $ \props ->
            act Device{heos = HeosConnection{pid = PlayerId 1, sockets, props}, avr, state}
          commands <- reverse <$> readTVarIO seen
          pure (result, commands)
 where
  withPair = bracket (socketPair AF_UNIX Stream 0) (\(a, b) -> close a >> close b)
  params = HeosConnectionParams{commandTimeout = Seconds 1, heartbeatDelay = Seconds 3600, maxLineLength = 64 * 1024, port = 1255, retryPolicy = constantDelay 10000, account = Nothing, address = Nothing, logger = mempty}

-- | The live state as the tracker left it in 'withFakeDevice'.
cachedState :: LiveState
cachedState = LiveState{nowPlaying = Nothing, volume = 15, muted = Off, playState = Play}

-- | The device after the tracker re-read the catalogue: the same device,
--   its catalogue changed in place, as 'sources_changed' leaves it.
withCatalogue :: (Catalogue -> Catalogue) -> Device -> IO Device
withCatalogue f d = d <$ atomically (modifyTVar' d.state (\s -> s{catalogue = f s.catalogue}))

-- | The device after an event changed its live state.
withLiveState :: (LiveState -> LiveState) -> Device -> IO Device
withLiveState f d = d <$ atomically (modifyTVar' d.state (\s -> s{live = f s.live}))

-- What the device would have been found with: the recorded players and
-- sources, Tidal's criteria for Tidal (sid 10), none for TuneIn (sid 3).
recordedCatalogue :: IO Catalogue
recordedCatalogue = do
  player <- recorded "get_player_info.json"
  players <- recorded "get_players.json"
  sources <- recorded "get_music_sources.json"
  tidal <- recorded "search_criteria.json"
  pure Catalogue{player, players, sources, criteria = Map.fromList [(SourceId 10, tidal), (SourceId 3, [])], account = Nothing}

-- The payload of a recorded reply, decoded.
recorded :: (FromJSON a) => FilePath -> IO a
recorded file =
  eitherDecodeFileStrict @Envelope ("test/fixtures/responses" </> file)
    >>= either fail pure
    >>= decodePayload
