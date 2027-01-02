module Heos.ConnectionSpec (spec) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (async, cancel, concurrently, race, wait, withAsync)
import Control.Concurrent.STM (TChan, TVar, atomically, check, modifyTVar', newEmptyTMVarIO, newTVarIO, readTChan, readTVar, readTVarIO)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_, forever, when)
import Control.Retry (constantDelay)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text.Encoding qualified as T
import Heos.App (runApp)
import Heos.Error (CommandError (..), ConnectionError (..))
import Heos.FakeDevice (answering, answeringWith, commandPath, complaints, connected, connectedAs, eventLine, failReply, fixture, loopback, messageReply, scripted, silent)
import Heos.Internal (Command (..), HeosEnv (..), HeosEvent (..), HeosParams (..), HeosSockets (..), HeosState (..), Owner (..), Waiting (..), decodeQuery, getPlayerId, ownerOf, readLines, recv, savePlayer, sendAll)
import Heos.Internal qualified as Heos
import Heos.Logger (Severity (..), capturing)
import Heos.Types (ContainerId (..), Player (..), PlayerId (..), SourceId (..))
import Network.Socket (Family (AF_UNIX), Socket, SocketType (Stream), close, socketPair)
import System.Info (os)
import System.Timeout (timeout)
import Test.Hspec

-- ConnectionError carries a SomeException in BackgroundFailure and so has
-- no Eq: tests match on the constructor instead.
isConnectionLost, isLineTooLong, isNoPlayers :: ConnectionError -> Bool
isConnectionLost = \case ConnectionLost -> True; _ -> False
isLineTooLong = \case LineTooLong -> True; _ -> False
isNoPlayers = \case NoPlayers -> True; _ -> False

-- What a forked waiter reports once the link is gone.
failedWithLost :: Maybe (Either ConnectionError a) -> Bool
failedWithLost = \case Just (Left ConnectionLost) -> True; _ -> False

-- A pair of connected sockets, no network involved. `ours` goes to
-- runConnection; the test writes into `theirs`, playing the receiver.
withSocketPair :: ((Socket, Socket) -> IO a) -> IO a
withSocketPair = bracket (socketPair AF_UNIX Stream 0) (\(a, b) -> close a >> close b)

responseLine :: ByteString
responseLine =
  "{\"heos\": {\"command\": \"player/volume_up\", \"result\": \"success\", \"message\": \"pid=1&step=1\"}}\r\n"

pendingLine :: ByteString
pendingLine =
  "{\"heos\": {\"command\": \"browse/search\", \"result\": \"success\", \"message\": \"command under process&sid=10\"}}\r\n"

volumeEvent :: ByteString -> HeosEvent
volumeEvent level = HeosEvent "player_volume_changed" (decodeQuery ("pid=1&level=" <> T.decodeUtf8 level))

-- Reading from the channel must not hang the whole suite when the reader
-- is broken: give up after a second.
nextEvent :: TChan HeosEvent -> IO HeosEvent
nextEvent ch =
  timeout 1000000 (atomically (readTChan ch))
    >>= maybe (fail "no event arrived within a second") pure

-- The recorded player, whole: GetPlayers decodes its reply into [Player].
getPlayersLine :: ByteString
getPlayersLine =
  "{\"heos\": {\"command\": \"player/get_players\", \"result\": \"success\", \"message\": \"\"}, \"payload\": [{\"name\": \"Marantz MODEL 60n\", \"pid\": -1245882071, \"model\": \"Marantz MODEL 60n\", \"version\": \"3.139.173\", \"ip\": \"192.168.1.241\", \"network\": \"wifi\", \"lineout\": 0, \"serial\": \"ABCD012345678\"}]}\r\n"

-- The pid in getPlayersLine.
model60n :: PlayerId
model60n = PlayerId (-1245882071)

noPlayersLine :: ByteString
noPlayersLine =
  "{\"heos\": {\"command\": \"player/get_players\", \"result\": \"success\", \"message\": \"\"}, \"payload\": []}\r\n"

-- A home with three players, the kitchen in the middle and a study with a
-- Russian name last.
threePlayersLine :: ByteString
threePlayersLine =
  "{\"heos\": {\"command\": \"player/get_players\", \"result\": \"success\", \"message\": \"\"}, \"payload\": ["
    <> BS.intercalate ", " [player "Bedroom" "1", player "Kitchen" "2", player (T.encodeUtf8 "Кабинет") "3"]
    <> "]}\r\n"
 where
  player name pid = "{\"name\": \"" <> name <> "\", \"pid\": " <> pid <> ", \"model\": \"HEOS 1\", \"version\": \"3.139.173\", \"ip\": \"192.168.1.24" <> pid <> "\", \"network\": \"wifi\", \"lineout\": 0, \"serial\": \"ABCD\"}"

heartBeatLine :: ByteString
heartBeatLine =
  "{\"heos\": {\"command\": \"system/heart_beat\", \"result\": \"success\", \"message\": \"\"}}\r\n"

volumeReply :: Int -> ByteString
volumeReply n =
  "{\"heos\": {\"command\": \"player/get_volume\", \"result\": \"success\", \"message\": \"pid=1&level=10&SEQUENCE=" <> BC.pack (show n) <> "\"}}\r\n"

failedLine :: ByteString
failedLine =
  "{\"heos\": {\"command\": \"player/get_players\", \"result\": \"fail\", \"message\": \"eid=2&text=ID Not Valid\"}}\r\n"

-- The volume as asked for, and as the amplifier tells it: without SEQUENCE.
askLevel :: Command Int
askLevel = GetVolume (PlayerId 1)

levelReply :: ByteString -> ByteString
levelReply level = messageReply "player/get_volume" ("pid=1&level=" <> level)

-- A fail reply to a command without a result: nothing to decode, so the
-- only way to notice it is the result field itself.
failedBeatLine :: ByteString
failedBeatLine =
  "{\"heos\": {\"command\": \"system/heart_beat\", \"result\": \"fail\", \"message\": \"eid=12&text=System error&syserrno=-1001\"}}\r\n"

-- A fail reply with no message at all: still a failure, just a mute one.
failedMuteLine :: ByteString
failedMuteLine =
  "{\"heos\": {\"command\": \"system/heart_beat\", \"result\": \"fail\"}}\r\n"

-- The library's own names run inside the connection's monad. The tests
-- are plain IO and hold the connection itself, so here the same names
-- take it as an argument.
sendCommand :: HeosEnv -> Command a -> IO a
sendCommand conn = runApp conn . Heos.sendCommand

subscribe :: HeosEnv -> IO (TChan HeosEvent)
subscribe conn = runApp conn Heos.subscribe

-- Send a command and, from the device's side of the socket pair, answer it:
-- wait for the command line, hand it to the check, then write the replies.
-- Returns what sendCommand came back with: the reply, decoded for the
-- command. Bounded, so a lost reply fails the test instead of hanging it.
exchange :: HeosEnv -> Socket -> Command a -> (ByteString -> IO ()) -> [ByteString] -> IO a
exchange conn theirs cmd inspect replies = do
  (reply, ()) <-
    concurrently
      (timeout 1000000 (sendCommand conn cmd) >>= maybe (fail "no reply within a second") pure)
      (recv theirs 4096 >>= inspect >> mapM_ (sendAll theirs) replies)
  pure reply

-- A one-second command timeout: long enough for a fake device that answers
-- at once, short enough to fail a test rather than hang it. Heartbeats are
-- an hour apart so they never interfere with the command under test.
testParams :: HeosParams
testParams = HeosParams{playerName = Nothing, commandTimeout = 1, heartbeatDelay = 3600, maxLineLength = 64 * 1024, port = 1255, retryPolicy = constantDelay 10000, account = Nothing, address = Nothing, logger = mempty}

-- The device's ends of both lanes: the test reads here what the daemon
-- sent and writes what the device would answer.
data Device = Device {devEvents :: Socket, devCommands :: Socket}

-- Two socket pairs, one per lane, our ends packed the way the connection
-- wants them.
withLanes :: (HeosSockets -> Device -> IO a) -> IO a
withLanes k =
  withSocketPair $ \(ourEvents, devEvents) ->
    withSocketPair $ \(ourCommands, devCommands) ->
      k (HeosSockets loopback ourEvents ourCommands) Device{devEvents, devCommands}

-- Which lane a command arrived on, for tests that answer on both.
data Lane = EventsLane | CommandsLane deriving (Show, Eq)

-- A device that answers on both lanes and logs every command with its
-- lane, newest first.
withAnsweringDevice :: Device -> (TVar [(Lane, ByteString)] -> IO a) -> IO a
withAnsweringDevice dev k = do
  seen <- newTVarIO []
  let record lane line = atomically $ modifyTVar' seen ((lane, line) :)
  withAsync (answering (record EventsLane) dev.devEvents) $ \_ ->
    withAsync (answering (record CommandsLane) dev.devCommands) $ \_ ->
      k seen

-- The connection over these sockets, with pid 1 set by hand, since no
-- player is asked for here.
runConn :: HeosParams -> HeosSockets -> (HeosEnv -> IO a) -> IO a
runConn = connectedAs (PlayerId 1)

-- The connection as it is before anybody asked for the player.
runConnection :: HeosParams -> HeosSockets -> (HeosEnv -> IO a) -> IO a
runConnection = connected

-- Most tests exercise one lane: `ours` becomes the commands socket and the
-- events lane stays idle (open, silent). The same reader serves both
-- sockets, so what these tests establish for one lane holds for the other.
runWith :: HeosParams -> Socket -> (HeosEnv -> IO a) -> IO a
runWith params ours act =
  withSocketPair $ \(idle, _) -> runConn params (HeosSockets loopback idle ours) act

run :: Socket -> (HeosEnv -> IO a) -> IO a
run = runWith testParams

-- How many commands are waited for right now.
inFlight :: HeosEnv -> IO Int
inFlight conn = Map.size . Map.filter (isJust . (.box)) <$> readTVarIO conn.state.waiting

spec :: Spec
spec = do
  describe "runConnection" $ do
    it "returns what the action returns" $
      withSocketPair $ \(ours, _) ->
        run ours (\_ -> pure (42 :: Int)) `shouldReturn` 42

    it "delivers events to a subscriber in the order they arrived" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          ch <- subscribe conn
          sendAll theirs (eventLine "player_volume_changed" "pid=1&level=20")
          sendAll theirs (eventLine "player_volume_changed" "pid=1&level=21")
          nextEvent ch `shouldReturn` volumeEvent "20"
          nextEvent ch `shouldReturn` volumeEvent "21"

    -- Responses and "command under process" are not events: subscribers
    -- must never see them. (Nobody waits for this response, so the reader
    -- reports it as a stray reply; see "what the reader reports".)
    it "passes only events to subscribers, not responses or pending notices" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          ch <- subscribe conn
          sendAll theirs responseLine
          sendAll theirs pendingLine
          sendAll theirs (eventLine "player_state_changed" "pid=1&state=play")
          nextEvent ch `shouldReturn` HeosEvent "player_state_changed" (decodeQuery "pid=1&state=play")

    -- recv hands out arbitrary chunks; a line split across two of them is
    -- still one line. Two writes with a pause in between force two recvs.
    it "reassembles an event that arrived in two pieces" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          ch <- subscribe conn
          let (firstHalf, secondHalf) = BS.splitAt 30 (eventLine "player_volume_changed" "pid=1&level=7")
          sendAll theirs firstHalf
          threadDelay 50000
          sendAll theirs secondHalf
          nextEvent ch `shouldReturn` volumeEvent "7"

    -- The delimiter itself can be cut in two: "\r" at the end of one recv,
    -- "\n" at the start of the next. The reader looks for it across the
    -- boundary, not only inside the new chunk.
    it "reassembles an event whose line end is split between two pieces" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          ch <- subscribe conn
          let line = eventLine "player_volume_changed" "pid=1&level=8"
              (firstHalf, secondHalf) = BS.splitAt (BS.length line - 1) line
          BS.last firstHalf `shouldBe` 13 -- "\r"
          sendAll theirs firstHalf
          threadDelay 50000
          sendAll theirs secondHalf
          nextEvent ch `shouldReturn` volumeEvent "8"

    -- A browse reply is far longer than one recv (4 KiB). The reader
    -- accumulates chunks until the line ends and delivers it whole.
    it "delivers a line many times longer than one recv" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          ch <- subscribe conn
          let msg = "pid=1&level=9&pad=" <> BC.replicate 20000 'x'
          sendAll theirs (eventLine "player_volume_changed" msg)
          nextEvent ch `shouldReturn` HeosEvent "player_volume_changed" (decodeQuery (T.decodeUtf8 msg))

    -- One byte per recv forces CR and LF into separate chunks.
    it "accepts a line at maxLineLength when CRLF is split across reads" $
      withSocketPair $ \(ours, theirs) -> do
        received <- newEmptyMVar
        sendAll theirs "1234\r\n"
        let reader = readLines "\r\n" 1 4 ours (putMVar received)
        timeout 1000000 (race reader (takeMVar received)) `shouldReturn` Just (Right "1234")

    -- Without a cap, a device that never sends "\r\n" would grow the
    -- reader's buffer forever. Past maxLineLength the link counts as broken.
    it "ends with LineTooLong when the device sends more than maxLineLength without a line end" $
      withSocketPair $ \(ours, theirs) -> do
        let stuck = runWith testParams{maxLineLength = 1000} ours $ \(_ :: HeosEnv) -> do
              sendAll theirs (BC.replicate 5000 'x')
              forever (threadDelay 100000)
        timeout 2000000 stuck `shouldThrow` isLineTooLong

    it "gives every subscriber its own copy of each event" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          ch1 <- subscribe conn
          ch2 <- subscribe conn
          sendAll theirs (eventLine "player_volume_changed" "pid=1&level=5")
          nextEvent ch1 `shouldReturn` volumeEvent "5"
          nextEvent ch2 `shouldReturn` volumeEvent "5"

    -- The device closing the connection must end runConnection with
    -- ConnectionLost, not leave the action waiting forever (and not spin the
    -- reader). It is ConnectionLost, not a plain IOException, so that
    -- withReconnect (stage 23) can tell a dropped link from any other error.
    it "fails with ConnectionLost, and stops the action, when the device closes the connection" $
      withSocketPair $ \(ours, theirs) -> do
        let stuck = run ours $ \(_ :: HeosEnv) -> do
              close theirs
              forever (threadDelay 100000)
        timeout 2000000 stuck `shouldThrow` isConnectionLost

  describe "sendCommand" $ do
    it "sends the rendered command with its SEQUENCE and returns the decoded reply" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          reply <-
            exchange
              conn
              theirs
              GetPlayers
              ( \sent -> do
                  sent `shouldSatisfy` BS.isPrefixOf "heos://player/get_players?"
                  sent `shouldSatisfy` BS.isInfixOf "SEQUENCE=0"
                  sent `shouldSatisfy` BS.isSuffixOf "\r\n"
              )
              [getPlayersLine]
          map (.pid) reply `shouldBe` [model60n]

    -- The trap from stage 7: "command under process" is not the reply.
    it "waits through a 'command under process' notice for the real reply" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          reply <- exchange conn theirs GetPlayers (const (pure ())) [pendingLine, getPlayersLine]
          map (.pid) reply `shouldBe` [model60n]

    -- A fail reply is checked before any decoding, so the device's own
    -- eid and text come through, whatever the command expected back.
    it "a failed reply carries the device's eid and text" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn ->
          exchange conn theirs GetPlayers (const (pure ())) [failedLine]
            `shouldThrow` (== Refused (Just 2) (Just "ID Not Valid"))

    -- The case that used to be swallowed: nothing to decode, so the fail
    -- would have come back as a plain ().
    it "a failed reply to a command without a result is an error, not ()" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn ->
          exchange conn theirs HeartBeat (const (pure ())) [failedBeatLine]
            `shouldThrow` (== Refused (Just 12) (Just "System error"))

    it "a failed reply without a message is still a failure" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn ->
          exchange conn theirs HeartBeat (const (pure ())) [failedMuteLine]
            `shouldThrow` (== Refused Nothing Nothing)

    it "a reply that names an error is a failure even without a result" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn ->
          exchange conn theirs HeartBeat (const (pure ())) ["{\"heos\": {\"command\": \"system/heart_beat\", \"message\": \"eid=9&text=Out of range\"}}\r\n"]
            `shouldThrow` (== Refused (Just 9) (Just "Out of range"))

    -- The device keeps the connection but has stopped reading, and what we
    -- send no longer fits on the way. A name of 5 MB makes that happen at
    -- once. Every other command waits for this one to end.
    it "a command the device does not take in ends the connection in time" $ do
      when (os == "mingw32") $ pendingWith "Windows takes in all of it at once, read or not"
      withSocketPair $ \(ours, _) ->
        timeout 3_000_000 (run ours $ \conn -> sendCommand conn (RenamePlaylist (SourceId 1025) (ContainerId "1") (T.decodeUtf8 (BC.replicate 5_000_000 'x'))))
          `shouldThrow` isConnectionLost

    it "nothing is in flight before a command and after its reply" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          inFlight conn `shouldReturn` 0
          _ <- exchange conn theirs HeartBeat (const (pure ())) [heartBeatLine]
          inFlight conn `shouldReturn` 0

    it "numbers commands from one counter, in order" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          _ <- exchange conn theirs HeartBeat (\sent -> sent `shouldSatisfy` BS.isInfixOf "SEQUENCE=0") [heartBeatLine]
          _ <- exchange conn theirs HeartBeat (\sent -> sent `shouldSatisfy` BS.isInfixOf "SEQUENCE=1") [heartBeatLine]
          _ <- exchange conn theirs GetPlayers (\sent -> sent `shouldSatisfy` BS.isInfixOf "SEQUENCE=2") [getPlayersLine]
          pure ()

    -- A reply whose SEQUENCE nobody waits for (late, after a timeout) must
    -- not be handed to whoever waits next.
    it "drops a reply with a SEQUENCE nobody is waiting for" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          let late = "{\"heos\": {\"command\": \"player/get_volume\", \"result\": \"success\", \"message\": \"pid=1&level=99&SEQUENCE=99\"}}\r\n"
          answer <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [late, volumeReply 0]
          answer `shouldBe` 10

    -- The one who asked is gone at once; the command itself stays in flight
    -- until the device answers it.
    it "a cancelled command leaves nothing behind once it is answered" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          gaveUp <- timeout 100000 (sendCommand conn HeartBeat)
          gaveUp `shouldSatisfy` isNothing
          inFlight conn `shouldReturn` 1
          sendAll theirs heartBeatLine
          threadDelay 50000
          Map.size <$> readTVarIO conn.state.waiting `shouldReturn` 0

    it "lets the next command through after a cancelled one" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          _ <- timeout 100000 (sendCommand conn HeartBeat)
          _ <- recv theirs 4096 -- the device swallows the abandoned command
          answer <- exchange conn theirs GetPlayers (const (pure ())) [getPlayersLine]
          map (.pid) answer `shouldBe` [model60n]

    -- The lock serialises commands, so two concurrent sendCommand calls
    -- still reach the device one at a time, and each gets its own reply.
    it "serialises concurrent commands and gives each its own reply" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          -- GADTs switch on MonoLocalBinds: a local that closes over conn is
          -- not generalised, so the signature keeps it usable at two types
          let bounded :: Command a -> IO a
              bounded cmd = timeout 1000000 (sendCommand conn cmd) >>= maybe (fail "no reply within a second") pure
              device = do
                first' <- recv theirs 4096
                sendAll theirs (if "heart_beat" `BS.isInfixOf` first' then heartBeatLine else getPlayersLine)
                second <- recv theirs 4096
                sendAll theirs (if "heart_beat" `BS.isInfixOf` second then heartBeatLine else getPlayersLine)
          ((a, b), ()) <- concurrently (concurrently (bounded HeartBeat) (bounded GetPlayers)) device
          a `shouldBe` ()
          map (.pid) b `shouldBe` [model60n]
          inFlight conn `shouldReturn` 0

    -- A reply nobody asked for must not be kept for the next command.
    -- The pause lets the reader see the stray while nobody waits.
    it "drops a stray reply instead of handing it to the next command" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          sendAll theirs getPlayersLine
          threadDelay 100000
          reply <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          reply `shouldBe` 10

    it "still delivers events that arrive while a command is waiting" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          ch <- subscribe conn
          reply <-
            exchange
              conn
              theirs
              GetPlayers
              (const (pure ()))
              [eventLine "player_volume_changed" "pid=1&level=3", getPlayersLine]
          map (.pid) reply `shouldBe` [model60n]
          nextEvent ch `shouldReturn` volumeEvent "3"

    it "serves two commands one after another" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          first' <- exchange conn theirs GetPlayers (const (pure ())) [getPlayersLine]
          second <- exchange conn theirs HeartBeat (const (pure ())) [heartBeatLine]
          map (.pid) first' `shouldBe` [model60n]
          second `shouldBe` ()

  -- Stage 20. The waiters here run in threads of their own, outside the
  -- race inside runConnection, the way heartbeat and MCP handlers will:
  -- nobody cancels them, so the only way they learn the link is gone is
  -- the Left the reader puts into their boxes on its way out.
  -- Stage 34: the reader drops what it cannot deliver or cannot read, and
  -- carries on. Dropping in silence would hide a device that misbehaves,
  -- so each dropped line shows up in the log, once, with enough of it to
  -- tell what it was. The messages are matched by what they must carry,
  -- not by their wording.
  describe "what the reader reports" $ do
    it "complains about a reply nobody is waiting for, naming the command" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          sendAll theirs getPlayersLine
          threadDelay 100000
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          said <- complaints <$> seen
          length said `shouldBe` 1
          said `shouldSatisfy` any ("player/get_players" `isInfixOf`)

    -- A log goes into bug reports, and a stray reply may be the one with
    -- the account in it. The full line is there for those who ask for Debug.
    it "keeps what a stray reply says out of the warning" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          sendAll theirs "{\"heos\": {\"command\": \"system/check_account\", \"result\": \"success\", \"message\": \"signed_in&un=me@example.com\"}}\r\n"
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          entries <- seen
          complaints entries `shouldSatisfy` (not . any ("example.com" `isInfixOf`))
          map snd entries `shouldSatisfy` any ("example.com" `isInfixOf`)

    -- The first command is number 0. It is given up on, and that is one
    -- complaint; its reply comes with the next one, and that is another.
    it "complains about a late reply to a command it gave up on" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{commandTimeout = 0.1, logger = spy} ours $ \conn -> do
          _ <- try @CommandError (sendCommand conn (SetVolume (PlayerId 1) 20)) -- times out
          _ <- recv theirs 4096
          already <- length . complaints <$> seen
          _ <- exchange conn theirs askLevel (const (pure ())) [messageReply "player/set_volume" "pid=1&level=20&SEQUENCE=0", volumeReply 1]
          said <- drop already . complaints <$> seen
          length said `shouldBe` 1
          said `shouldSatisfy` any ("player/set_volume" `isInfixOf`)

    -- A line that is not JSON at all: nothing to route. The reader says so
    -- and goes on reading; the next command is served. The line itself is
    -- quoted at Debug.
    it "complains about a line it cannot read, and carries on" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          sendAll theirs "this is not json\r\n"
          answer <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          answer `shouldBe` 10
          entries <- seen
          length (complaints entries) `shouldBe` 1
          map snd entries `shouldSatisfy` any ("this is not json" `isInfixOf`)

    it "complains about every line it drops, not only the first" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          sendAll theirs "first\r\n"
          sendAll theirs getPlayersLine
          sendAll theirs "third\r\n"
          threadDelay 100000
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          length . complaints <$> seen `shouldReturn` 3

    it "has nothing to complain about in an ordinary exchange" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          ch <- subscribe conn
          sendAll theirs (eventLine "player_volume_changed" "pid=1&level=20")
          nextEvent ch `shouldReturn` volumeEvent "20"
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 1]
          complaints <$> seen `shouldReturn` []

    -- "command under process" is the device saying the real reply will
    -- follow: part of the protocol, not something to report.
    it "does not complain about a 'command under process' notice" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          sendAll theirs pendingLine
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          complaints <$> seen `shouldReturn` []

  -- Stage 34: every command leaves a trace, so the log can answer "what
  -- did the daemon do, and how did it end". A command that went well is
  -- routine and stays below Warn; one that failed is a complaint carrying
  -- the reason. The exception still reaches the caller as before.
  describe "what a command reports" $ do
    it "notes every command it served, below Warn" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          _ <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 1]
          entries <- seen
          length entries `shouldSatisfy` (>= 2)
          complaints entries `shouldBe` []

    it "complains about a command the device refused, with the device's reason" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          exchange conn theirs GetPlayers (const (pure ())) [failedLine]
            `shouldThrow` (== Refused (Just 2) (Just "ID Not Valid"))
          complaints <$> seen >>= (`shouldSatisfy` any ("ID Not Valid" `isInfixOf`))

    it "complains about a command the device never answered" $
      withSocketPair $ \(ours, _) -> do
        (spy, seen) <- capturing
        runWith testParams{commandTimeout = 0.1, logger = spy} ours $ \conn -> do
          outcome <- timeout 2000000 (try @CommandError (sendCommand conn HeartBeat))
          outcome `shouldBe` Just (Left NoReply)
          complaints <$> seen >>= (`shouldSatisfy` (not . null))

    it "complains about a command cut short by the device hanging up" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        result <- newEmptyMVar
        -- In a thread of its own, as the commands of the daemon are: what runs
        -- inside the connection is stopped together with it, and may not get
        -- to write its line.
        _ <- try @ConnectionError $ runWith testParams{logger = spy} ours $ \conn -> do
          _ <- forkIO (try (sendCommand conn (GetVolume (PlayerId 1))) >>= putMVar result)
          _ <- recv theirs 4096
          close theirs
          threadDelay 2_000_000
        outcome <- timeout 2_000_000 (takeMVar result)
        outcome `shouldSatisfy` \case Just (Left ConnectionLost) -> True; _ -> False
        complaints <$> seen >>= (`shouldSatisfy` any ("GetVolume" `isInfixOf`))

    -- One line per command, whether it went well or not: a failure is
    -- not also counted as a success.
    it "does not note a failed command as served" $
      withSocketPair $ \(ours, theirs) -> do
        (spy, seen) <- capturing
        runWith testParams{logger = spy} ours $ \conn -> do
          exchange conn theirs GetPlayers (const (pure ())) [failedLine]
            `shouldThrow` (== Refused (Just 2) (Just "ID Not Valid"))
          entries <- seen
          [msg | (sev, msg) <- entries, sev < Warn] `shouldBe` []

  describe "when the connection dies" $ do
    it "a command waiting for its reply fails with ConnectionLost, not a hang" $
      withSocketPair $ \(ours, theirs) -> do
        result <- newEmptyMVar
        connVar <- newEmptyMVar
        outcome <- timeout 2000000 $ try @SomeException $ run ours $ \conn -> do
          putMVar connVar conn
          _ <- forkIO (try @ConnectionError (sendCommand conn HeartBeat) >>= putMVar result)
          threadDelay 100000 -- let it register its box and send
          close theirs -- the device goes away
          forever (threadDelay 100000) :: IO ()
        outcome `shouldSatisfy` \o -> case o of Just (Left _) -> True; _ -> False
        timeout 1000000 (takeMVar result) >>= (`shouldSatisfy` failedWithLost)
        conn <- takeMVar connVar
        inFlight conn `shouldReturn` 0

    it "a command still waiting when the action ends fails with ConnectionLost" $
      withSocketPair $ \(ours, _) -> do
        result <- newEmptyMVar
        run ours $ \conn -> do
          _ <- forkIO (try @ConnectionError (sendCommand conn HeartBeat) >>= putMVar result)
          threadDelay 100000
        -- runConnection returned: the reader was cancelled and failed the waiter
        timeout 1000000 (takeMVar result) >>= (`shouldSatisfy` failedWithLost)

    -- The sender is forked first and sends only once the reader is gone:
    -- closing the socket ends runConnection at once, so nothing can be
    -- forked after that from inside the action.
    it "a command sent after the device went away fails with ConnectionLost" $ do
      when (os == "mingw32") $ pendingWith "Windows lets one write to a pair whose other end is closed"
      withSocketPair $ \(ours, theirs) -> do
        result <- newEmptyMVar
        _ <- timeout 2000000 $ try @SomeException $ run ours $ \conn -> do
          _ <- forkIO (threadDelay 100000 >> try @ConnectionError (sendCommand conn HeartBeat) >>= putMVar result)
          close theirs
          forever (threadDelay 100000) :: IO ()
        timeout 1000000 (takeMVar result) >>= (`shouldSatisfy` failedWithLost)

  -- Stage 21. A 100 ms timeout here; the daemon uses 5 s.
  describe "when the device is silent" $ do
    it "gives up with NoReply and leaves nothing in flight" $
      withSocketPair $ \(ours, _) ->
        runWith testParams{commandTimeout = 0.1} ours $ \conn -> do
          outcome <- timeout 2000000 (try @CommandError (sendCommand conn HeartBeat))
          outcome `shouldBe` Just (Left NoReply)
          inFlight conn `shouldReturn` 0

    -- The reply to the abandoned command turns up late: nobody waits for it
    -- any more, so it is dropped, and the next command gets its own reply.
    it "drops the late reply and serves the next command" $
      withSocketPair $ \(ours, theirs) ->
        runWith testParams{commandTimeout = 0.1} ours $ \conn -> do
          _ <- try @CommandError (sendCommand conn HeartBeat) -- times out
          _ <- recv theirs 4096 -- the device finally reads the abandoned command...
          sendAll theirs heartBeatLine -- ...and answers it, too late
          threadDelay 50000
          answer <- exchange conn theirs GetPlayers (const (pure ())) [getPlayersLine]
          map (.pid) answer `shouldBe` [model60n]

    -- The realistic order: the late reply turns up after the next command
    -- has registered its box. Neither reply carries a SEQUENCE (heart_beat
    -- has no arguments, and the device composes "level=" itself, NOTES), so
    -- "the only box in flight" is not enough to tell them apart: only the
    -- command the reply names is. Today the heart_beat reply lands in the
    -- get_volume box and the caller gets an Unreadable for a reply that
    -- was never meant for it.
    it "does not hand a late reply to the next command just because it is the only one in flight" $
      withSocketPair $ \(ours, theirs) ->
        runWith testParams{commandTimeout = 0.1} ours $ \conn -> do
          _ <- try @CommandError (sendCommand conn HeartBeat) -- times out
          _ <- recv theirs 4096 -- the device reads the abandoned heart_beat
          -- the device reads get_volume, so the box is registered by now, and
          -- only then answers: the late beat first, the real reply after
          level <- exchange conn theirs (GetVolume (PlayerId 1)) (const (pure ())) [heartBeatLine, messageReply "player/get_volume" "pid=1&level=10"]
          level `shouldBe` 10

    -- Worse when the next command returns (): the late success passes for
    -- its reply, nothing is decoded, nobody notices, and the device's real
    -- answer, a refusal, goes stray.
    it "does not let a late success stand in for the reply to a command the device then refuses" $
      withSocketPair $ \(ours, theirs) ->
        runWith testParams{commandTimeout = 0.1} ours $ \conn -> do
          _ <- try @CommandError (sendCommand conn HeartBeat) -- times out
          _ <- recv theirs 4096 -- the device reads the abandoned heart_beat
          exchange conn theirs (SetVolume (PlayerId 1) 20) (const (pure ())) [heartBeatLine, failReply "player/set_volume" "eid=9&text=Out of range"]
            `shouldThrow` (== Refused (Just 9) (Just "Out of range"))

    -- The volume was 45 when it was asked for, and the device took too long.
    -- Then somebody turned it down to 5, and it is asked for once more. The
    -- amplifier puts no SEQUENCE in this reply: 45 must not pass for the
    -- volume of now, "a bit quieter" would then be 43.
    it "does not take a late volume for that of now, and gives the connection up" $
      withSocketPair $ \(ours, theirs) ->
        runWith
          testParams{commandTimeout = 0.1}
          ours
          ( \conn -> do
              _ <- try @CommandError (sendCommand conn askLevel) -- times out
              _ <- recv theirs 4096
              exchange conn theirs askLevel (const (pure ())) [levelReply "45", levelReply "5"]
          )
          `shouldThrow` isConnectionLost

    it "asks for the volume again when the late reply came before that" $
      withSocketPair $ \(ours, theirs) ->
        runWith testParams{commandTimeout = 0.1} ours $ \conn -> do
          _ <- try @CommandError (sendCommand conn askLevel) -- times out
          _ <- recv theirs 4096
          sendAll theirs (levelReply "45")
          threadDelay 50000
          exchange conn theirs askLevel (const (pure ())) [levelReply "5"] `shouldReturn` 5

    -- The bedroom asks how loud it is and hears "45" about the kitchen.
    it "does not take the volume of another player for that of its own" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn ->
          exchange conn theirs askLevel (const (pure ())) [messageReply "player/get_volume" "pid=2&level=45", levelReply "15"] `shouldReturn` 15

    -- A device that answers its heartbeats and nothing else, for weeks. What
    -- is remembered about the commands it never answered must not grow.
    it "does not remember for ever the commands that were never answered" $
      withSocketPair $ \(ours, _) ->
        runWith testParams{commandTimeout = 0.005} ours $ \conn -> do
          forM_ [1 .. 120 :: Int] $ \_ -> try @CommandError (sendCommand conn askLevel)
          numbers <- Map.keys <$> readTVarIO conn.state.waiting
          numbers `shouldBe` [20 .. 119]

  describe "a cancelled command" $ do
    it "keeps the next one waiting until it is answered, and takes its own answer" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          first <- async (sendCommand conn askLevel)
          _ <- recv theirs 4096
          cancel first
          second <- async (sendCommand conn askLevel)
          silent theirs `shouldReturn` True
          sendAll theirs (levelReply "45")
          _ <- recv theirs 4096
          sendAll theirs (levelReply "5")
          wait second `shouldReturn` 5

    -- A megabyte does not fit on the way at once: the cancel comes when a
    -- part of the line is gone. The rest has to follow it.
    it "does not leave half a line for the next one to be glued to" $
      withSocketPair $ \(ours, theirs) ->
        run ours $ \conn -> do
          long <- async (sendCommand conn (RenamePlaylist (SourceId 1025) (ContainerId "1") (T.decodeUtf8 (BC.replicate 1_000_000 'x'))))
          threadDelay 50_000
          cancel long
          seen <- newTVarIO []
          -- A short reply: an echo of the megabyte would be too long a line.
          withAsync (answeringWith (\line -> messageReply (commandPath line) "") (\line -> atomically (modifyTVar' seen (line :))) theirs) $ \_ ->
            sendCommand conn HeartBeat
          commands <- reverse <$> readTVarIO seen
          map commandPath commands `shouldBe` ["browse/rename_playlist", "system/heart_beat"]

  -- Stage 22. Heartbeats every 50 ms here; the daemon sends one every 30 s.
  describe "heartbeat" $ do
    -- The device drops a socket that stays silent, so each lane gets its
    -- own beats.
    it "sends system/heart_beat on each socket at the configured interval" $
      withLanes $ \sockets dev ->
        withAnsweringDevice dev $ \seen -> do
          let params = testParams{heartbeatDelay = 0.05}
              beatsOn lane = length . filter ((== lane) . fst)
          -- wait for three beats on each lane, then let the action end
          done <- timeout 2000000 $ runConnection params sockets $ \_ ->
            atomically $ readTVar seen >>= \l -> check (beatsOn EventsLane l >= 3 && beatsOn CommandsLane l >= 3)
          done `shouldBe` Just ()
          readTVarIO seen >>= \l -> map (commandPath . snd) l `shouldSatisfy` all (== "system/heart_beat")

    -- Beats are housekeeping: two lines per interval, all day long, would
    -- bury the commands a person looks for. A beat that went well stays
    -- below Info, and the connection ending is no complaint either.
    it "keeps the beats out of the log at the default level" $
      withLanes $ \sockets dev ->
        withAnsweringDevice dev $ \seen -> do
          (spy, said) <- capturing
          let params = testParams{heartbeatDelay = 0.05, logger = spy}
              beatsOn lane = length . filter ((== lane) . fst)
          -- three beats on each lane, and every one of them answered
          _ <- timeout 2000000 $ runConnection params sockets $ \conn -> atomically $ do
            l <- readTVar seen
            unanswered <- readTVar conn.state.waiting
            check (beatsOn EventsLane l >= 3 && beatsOn CommandsLane l >= 3 && Map.null unanswered)
          entries <- said
          [msg | (sev, msg) <- entries, sev >= Info, "HeartBeat" `isInfixOf` msg] `shouldBe` []
          complaints <$> said `shouldReturn` []

    -- A heartbeat nobody answers is how the daemon learns the link is dead
    -- without anyone sending a command: the connection must end with an
    -- error, not idle on.
    it "ends the connection when a heartbeat gets no reply" $
      withSocketPair $ \(ours, _) -> do
        let params = testParams{heartbeatDelay = 0.05, commandTimeout = 0.1}
        outcome <- timeout 2000000 $ try @SomeException $ runWith params ours $ \_ ->
          forever (threadDelay 100000) :: IO ()
        outcome `shouldSatisfy` \o -> case o of Just (Left _) -> True; _ -> False

    -- A refused heartbeat (result=fail) is a dead link as much as a silent
    -- one. Nobody outside asked for the beat, so the device's reply is of
    -- no use to anyone: what comes out of the connection must say "the
    -- link is gone", in the one type 'withReconnect' acts on. Today the
    -- Refused itself escapes; and with both lanes refusing, which
    -- exception escapes depends on which heartbeat went first: the other
    -- one, cancelled mid-flight, gets ConnectionLost from the readers'
    -- clean-up and may win the race. The error of a background thread
    -- should be wrapped once, at the place it is collected, so that the
    -- outside never sees this lottery.
    it "ends the connection with a ConnectionError, not the device's reply, when a heartbeat is refused" $
      withLanes $ \sockets dev -> do
        let params = testParams{heartbeatDelay = 0.05}
            refusing = answeringWith (scripted [("system/heart_beat", failedBeatLine)]) (const (pure ()))
        withAsync (refusing dev.devEvents) $ \_ ->
          withAsync (refusing dev.devCommands) $ \_ -> do
            outcome <- timeout 2000000 $ try @ConnectionError $ runConnection params sockets $ \_ ->
              forever (threadDelay 100000) :: IO ()
            outcome `shouldSatisfy` \o -> case o of Just (Left _) -> True; _ -> False

  describe "savePlayer" $ do
    let choosing players playerName logger = withLanes $ \sockets dev ->
          withAsync (answeringWith (scripted [("player/get_players", players)]) (const (pure ())) dev.devCommands) $ \_ ->
            runConnection testParams{playerName, logger} sockets $ \conn -> runApp conn (savePlayer >> getPlayerId)

    -- With no name in the parameters it is whatever the device lists first
    -- in get_players.
    it "takes the pid of the first player the device lists" $
      withLanes $ \sockets dev -> do
        players <- fixture "get_players.json"
        withAsync (answeringWith (scripted [("player/get_players", players)]) (const (pure ())) dev.devCommands) $ \_ -> do
          pid <- runConnection testParams sockets $ \conn -> runApp conn (savePlayer >> getPlayerId)
          pid `shouldBe` PlayerId (-1245882071)

    it "takes the player with the name given, wherever it is in the list" $
      choosing threePlayersLine (Just "Kitchen") mempty `shouldReturn` PlayerId 2

    it "does not mind the letter case of the name, in any alphabet" $ do
      choosing threePlayersLine (Just "kitchen") mempty `shouldReturn` PlayerId 2
      choosing threePlayersLine (Just "кабинет") mempty `shouldReturn` PlayerId 3

    -- Playing in the wrong room is worse than not playing: a name nobody
    -- has never falls back to the first player. The error names the
    -- players there are, so a typo is easy to put right.
    it "ends with PlayerNotFound, naming the players there are, when none has the name" $
      choosing threePlayersLine (Just "Kichen") mempty
        `shouldThrow` (\case PlayerNotFound "Kichen" ["Bedroom", "Kitchen", "Кабинет"] -> True; _ -> False)

    it "does not take a part of the name for the name" $
      choosing threePlayersLine (Just "Kit") mempty
        `shouldThrow` (\case PlayerNotFound{} -> True; _ -> False)

    it "warns that there is a choice when there are several players and no name" $ do
      (spy, seen) <- capturing
      choosing threePlayersLine Nothing spy `shouldReturn` PlayerId 1
      warnings <- complaints <$> seen
      warnings `shouldSatisfy` \case [msg] -> all (`isInfixOf` msg) ["Bedroom", "Kitchen", "playerName"]; _ -> False

    it "does not warn when a name is given, or when there is only one player" $ do
      (spy, seen) <- capturing
      _ <- choosing threePlayersLine (Just "Kitchen") spy
      _ <- choosing getPlayersLine Nothing spy
      complaints <$> seen `shouldReturn` []

    it "ends with NoPlayers when the list is empty, even with a name" $
      choosing noPlayersLine (Just "Kitchen") mempty `shouldThrow` isNoPlayers

    -- No players yet (the device is still coming up): a ConnectionError,
    -- so the reconnect loop tries again.
    it "ends with NoPlayers when the list is empty" $
      withLanes $ \sockets dev ->
        withAsync (answeringWith (scripted [("player/get_players", noPlayersLine)]) (const (pure ())) dev.devCommands) $ \_ ->
          runConnection testParams sockets (\conn -> runApp conn savePlayer)
            `shouldThrow` isNoPlayers

    -- A start-up command that gets no reply means the connection is no good:
    -- it throws rather than carrying on without a player, and the reconnect
    -- loop takes it from there.
    it "ends with NoReply when the device doesn't answer" $
      withLanes $ \sockets _ ->
        runConnection testParams{commandTimeout = 0.1} sockets (\conn -> runApp conn savePlayer)
          `shouldThrow` (== NoReply)

  describe "two sockets" $ do
    it "sends commands over the commands socket only" $
      withLanes $ \sockets dev ->
        runConn testParams sockets $ \conn -> do
          _ <- exchange conn dev.devCommands (GetVolume (PlayerId 1)) (const (pure ())) [volumeReply 0]
          silent dev.devEvents `shouldReturn` True

    it "delivers events from the events socket to subscribers" $
      withLanes $ \sockets dev ->
        runConn testParams sockets $ \conn -> do
          ch <- subscribe conn
          sendAll dev.devEvents (eventLine "player_volume_changed" "pid=1&level=7")
          nextEvent ch `shouldReturn` volumeEvent "7"

    -- Either socket going away is the end of the connection: the reader
    -- on it throws, and the race takes the rest down.
    it "ends with ConnectionLost when the device closes the events socket" $
      withLanes $ \sockets dev ->
        runConn testParams sockets (\_ -> close dev.devEvents >> forever (threadDelay 100000) :: IO ())
          `shouldThrow` isConnectionLost

  describe "ownerOf" $ do
    -- Boxes are TMVars, which compare by identity but have no Show: hence
    -- `is` instead of shouldBe.
    let is got want = (got == want) `shouldBe` True
        volume = "player/get_volume"
        waitingFor path box = Waiting{path, pid = Just (PlayerId 1), box = Just box}
        givenUp path = Waiting{path, pid = Just (PlayerId 1), box = Nothing}
        twoInFlight = do
          a <- newEmptyTMVarIO
          b <- newEmptyTMVarIO
          pure (a, b, Map.fromList [(7, waitingFor volume a), (8, waitingFor "browse/search" b)])

    it "goes by the reply's SEQUENCE" $ do
      (a, b, commands) <- twoInFlight
      ownerOf "browse/search" (Just "sid=10&SEQUENCE=8") commands `is` Owner b
      ownerOf volume (Just "SEQUENCE=7&pid=1") commands `is` Owner a

    it "finds nobody for a SEQUENCE nobody is waiting for" $ do
      (_, _, commands) <- twoInFlight
      ownerOf "browse/search" (Just "pid=1&SEQUENCE=9") commands `is` Stranger

    -- The number matches but the command does not: a device echoing the
    -- wrong thing. Not ours.
    it "refuses a SEQUENCE match when the command differs" $ do
      (_, _, commands) <- twoInFlight
      ownerOf volume (Just "sid=10&SEQUENCE=8") commands `is` Stranger

    it "without a SEQUENCE goes by the name of the command" $ do
      (a, _, commands) <- twoInFlight
      ownerOf volume (Just "pid=1&level=10") commands `is` Owner a

    it "without a SEQUENCE and no message still goes by the name" $ do
      c <- newEmptyTMVarIO
      ownerOf "system/heart_beat" Nothing (Map.singleton 3 (waitingFor "system/heart_beat" c)) `is` Owner c

    it "without a SEQUENCE is nobody's when the command waited for is another" $ do
      c <- newEmptyTMVarIO
      ownerOf "browse/search" (Just "eid=12&text=System error") (Map.singleton 3 (waitingFor volume c)) `is` Stranger

    it "with nothing in flight is nobody's" $
      ownerOf "system/heart_beat" (Just "") Map.empty `is` Stranger

    -- A SEQUENCE that isn't a number is as good as none.
    it "treats a non-numeric SEQUENCE as absent" $ do
      (a, _, commands) <- twoInFlight
      ownerOf volume (Just "pid=1&SEQUENCE=abc") commands `is` Owner a

    it "knows the reply to a command that was given up on" $ do
      ownerOf volume (Just "pid=1&level=45") (Map.singleton 3 (givenUp volume)) `is` Late 3
      ownerOf volume (Just "pid=1&level=45") (Map.fromList [(3, givenUp volume), (5, givenUp volume)]) `is` Late 3
      ownerOf "player/set_volume" (Just "pid=1&level=9&SEQUENCE=3") (Map.singleton 3 (givenUp "player/set_volume")) `is` Late 3

    -- Asked at 45, no answer in time; the user turned it down to 5; asked
    -- again. "45" may be to either, and "5" would look just the same.
    it "does not guess between a command given up on and the same one now" $ do
      c <- newEmptyTMVarIO
      ownerOf volume (Just "pid=1&level=45") (Map.fromList [(3, givenUp volume), (4, waitingFor volume c)]) `is` Unclear

    -- The kitchen is at 45. That is no answer to "how loud is the bedroom".
    it "does not take the reply about another player" $ do
      c <- newEmptyTMVarIO
      let asked = Map.singleton 3 (waitingFor volume c)
      ownerOf volume (Just "pid=2&level=45") asked `is` Stranger
      ownerOf volume (Just "pid=1&level=15") asked `is` Owner c
      ownerOf volume (Just "pid=2&level=45&SEQUENCE=3") asked `is` Stranger

    it "has nothing to guess when the reply carries its SEQUENCE" $ do
      c <- newEmptyTMVarIO
      let set = "player/set_volume"
      ownerOf set (Just "pid=1&level=9&SEQUENCE=4") (Map.fromList [(3, givenUp set), (4, waitingFor set c)]) `is` Owner c
