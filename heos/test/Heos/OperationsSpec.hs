-- | The operations over a fake device: each action must turn into the
--   right command on the wire, each query must be answered from the
--   catalogue or the cache without a command, and each reply must become
--   the right value. Nothing here is about sockets; that is
--   ConnectionSpec's job. The telnet side is AvrSpec's.
module Heos.OperationsSpec (spec) where

import Control.Concurrent (forkIO, modifyMVar_, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay, withMVar)
import Control.Concurrent.Async (async, cancel, wait, withAsync)
import Control.Concurrent.STM (atomically, check, readTVar, readTVarIO)
import Control.Exception (throwIO)
import Control.Monad (forM_, forever, void, when, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Char (isDigit)
import Data.IORef (atomicModifyIORef', modifyIORef, newIORef, readIORef)
import Data.Map qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTime)
import Heos.Error (AvrError (..), CommandError (..), ConnectionError (Unavailable))
import Heos.FakeDevice (catalogueReplies, commandPath, commandQuery, complaints, doing, dropSeq, emptySearch, eventLine, failReply, fixture, levelOf, ourFixture, replyTo, scripted, sent, withCatalogue, withFakeDeviceAfter, withLive, withLiveState)
import Heos.Internal (Catalogue (..), DeviceEnv (..), DeviceState (..), HeosEnv (..), HeosState (..), LiveState (..))
import Heos.Logger (capturing)
import Heos.Operations
import Heos.Types
import System.Timeout (timeout)
import Test.Hspec

-- What the device was told to do, without the questions it was asked.
changes :: [ByteString] -> [(ByteString, ByteString)]
changes = filter (not . ("player/get_" `BS.isPrefixOf`) . fst) . sent

isUnreadable :: CommandError -> Bool
isUnreadable = \case Unreadable _ -> True; _ -> False

-- A device with this many tracks in the queue: it gives 100 at a time.
longQueue :: Int -> ByteString -> ByteString
longQueue total line
  | from >= total = failReply "player/get_queue" "eid=9&text=Out of range"
  | otherwise = "{\"heos\": {\"command\": \"player/get_queue\", \"result\": \"success\", \"message\": \"pid=1&returned=" <> num (length part) <> "&count=" <> num total <> "\"}, \"payload\": [" <> BS.intercalate "," part <> "]}\r\n"
 where
  from = maybe 0 fst (BC.readInt (BS.drop 6 (snd (BS.breakSubstring "range=" line))))
  part = [track n | n <- [from + 1 .. min total (from + 100)]]
  track n = "{\"song\": \"s\", \"album\": \"a\", \"artist\": \"b\", \"image_url\": \"\", \"qid\": " <> num n <> ", \"mid\": \"1\", \"album_id\": \"2\"}"
  num = BC.pack . show

-- The same device with this many playlists: their ids are 1, 2, 3 and so on.
longShelf :: Int -> ByteString -> ByteString
longShelf total line = "{\"heos\": {\"command\": \"browse/browse\", \"result\": \"success\", \"message\": \"sid=1025&returned=" <> num (length part) <> "&count=" <> num total <> "\"}, \"payload\": [" <> BS.intercalate "," part <> "]}\r\n"
 where
  from = maybe 0 fst (BC.readInt (BS.drop 6 (snd (BS.breakSubstring "range=" line))))
  part = [playlist n | n <- [from + 1 .. min total (from + 100)]]
  playlist n = "{\"container\": \"yes\", \"type\": \"playlist\", \"cid\": \"" <> num n <> "\", \"playable\": \"yes\", \"name\": \"List\", \"image_url\": \"\"}"
  num = BC.pack . show

-- The SEQUENCE of a command: 0 for the first one a test sends.
number :: ByteString -> Int
number = maybe 0 fst . BC.readInt . BS.drop 9 . snd . BS.breakSubstring "SEQUENCE="

-- The same reply with another count, and with none.
counting :: ByteString -> Int -> ByteString
counting reply n = let (start, end) = BS.breakSubstring "&count=" reply in start <> "&count=" <> BC.pack (show n) <> BC.dropWhile isDigit (BS.drop 7 end)

withoutCount :: ByteString -> ByteString
withoutCount reply = let (start, end) = BS.breakSubstring "&count=" reply in start <> BC.dropWhile isDigit (BS.drop 7 end)

level :: Int -> (ByteString, ByteString)
level n = ("player/set_volume", "pid=1&level=" <> BC.pack (show n))

stopping :: (ByteString, ByteString)
stopping = ("player/set_play_state", "pid=1&state=stop")

-- The player the fake device comes with.
ours :: PlayerId
ours = PlayerId 1

-- A moment no test should reach. Close enough that a fade which never
-- succeeds fails its test instead of hanging it.
soon :: IO UTCTime
soon = addUTCTime 2.5 <$> getCurrentTime

isUnavailable :: ConnectionError -> Bool
isUnavailable = \case Unavailable -> True; _ -> False

-- Does these one after another, one per call; the last one from then on.
inTurn :: [IO a] -> IO (IO a)
inTurn acts = do
  asked <- newIORef (0 :: Int)
  pure $ atomicModifyIORef' asked (\n -> (n + 1, n)) >>= \n -> acts !! min n (length acts - 1)

-- A device that does not answer when it is told one of these volumes.
silentOn :: [Int] -> ByteString -> ByteString
silentOn levels line = if maybe False (`elem` levels) (levelOf line) then "" else replyTo line

-- A device that refuses to be set to one of these volumes: "Processing
-- previous command". It stays where it is.
tooBusyFor :: [Int] -> ByteString -> ByteString
tooBusyFor levels line
  | maybe False (`elem` levels) (levelOf line) = failReply "player/set_volume" "eid=13&text=Processing previous command"
  | otherwise = replyTo line

-- The device as it is found at this volume, with no music on, and with
-- another player than the one before.
at :: Int -> DeviceEnv -> IO DeviceEnv
at n = withLiveState (\l -> l{volume = n})

idle :: DeviceEnv -> IO DeviceEnv
idle = withLiveState (\l -> l{playState = Stop})

kitchen :: DeviceEnv -> IO DeviceEnv
kitchen d = modifyMVar_ d.heos.state.player (\p -> pure p{pid = PlayerId 2}) >> at 5 d

waitUntilVolume :: Int -> DeviceEnv -> IO ()
waitUntilVolume n d = atomically $ readTVar d.state >>= \s -> check (s.live.volume == n)

-- A device on which somebody turns the volume down to 3 when the fade has
-- brought it to 9.
turnedDown :: (DeviceEnv -> IO a) -> IO (a, [ByteString])
turnedDown = turnedDownThen replyTo

turnedDownThen :: (ByteString -> ByteString) -> (DeviceEnv -> IO a) -> IO (a, [ByteString])
turnedDownThen reply act = do
  device <- newEmptyMVar
  let turning _ line = when (levelOf line == Just 9) $ readMVar device >>= void . at 3
  withFakeDeviceAfter turning Nothing reply (\d -> putMVar device d >> act d)

-- A fade from 15 on a device that does not answer when told these volumes.
-- What is there after that, the second device decides. Returns how the fade
-- ended, and what the second device was told to do.
broken :: [Int] -> (DeviceEnv -> IO DeviceEnv) -> IO (Bool, [(ByteString, ByteString)])
broken silent found =
  fmap changes <$> withLive replyTo (\second -> do
    _ <- found second
    fst <$> withLive (silentOn silent) (\first -> do
      getDevice <- inTurn [pure first, pure second]
      soon >>= \end -> fadeOutBy mempty getDevice ours end 0.01))

-- A device on which somebody else sets the volume, right after it has done
-- what this path names: somebodySets 5 "player/get_play_state".
somebodySets :: Int -> ByteString -> (DeviceEnv -> IO a) -> IO (a, [ByteString])
somebodySets n path act = do
  device <- newEmptyMVar
  let turning _ line = when (commandPath line == path) $ readMVar device >>= void . at n
  withFakeDeviceAfter turning Nothing replyTo (\d -> putMVar device d >> act d)

-- A fade from 15 on a device that still plays for this long after it has
-- been stopped, in microseconds. Returns whether it played when the 15 came
-- back, and what it was told to do.
stoppingAfter :: Int -> IO ([PlayState], [(ByteString, ByteString)])
stoppingAfter lag = do
  device <- newEmptyMVar
  found <- newIORef []
  let set d state = void $ withLiveState (\l -> l{playState = state}) d
      lagging _ line
        | "state=stop" `BS.isInfixOf` line = do
            d <- readMVar device
            set d Play
            void . forkIO $ threadDelay lag >> set d Stop
        | levelOf line == Just 15 = do
            now <- readMVar device >>= readTVarIO . (.state)
            modifyIORef found (now.live.playState :)
        | otherwise = pure ()
  (_, cmds) <- withFakeDeviceAfter lagging Nothing replyTo $ \d -> do
    putMVar device d
    soon >>= \end -> fadeOutBy mempty (pure d) ours end 0.01
  (,changes cmds) <$> readIORef found

-- A fade that broke at 9 and is cancelled while there is no connection.
-- Returns what the device that comes next was told to do.
cancelledAfterBreak :: (DeviceEnv -> IO DeviceEnv) -> IO [(ByteString, ByteString)]
cancelledAfterBreak found = do
  lost <- newEmptyMVar
  (_, cmds) <- withLive replyTo $ \second -> do
    _ <- found second
    withLive (silentOn [9]) $ \first -> do
      getDevice <- inTurn [pure first, putMVar lost () >> threadDelay 60_000_000 >> pure second, pure second]
      fading <- soon >>= \end -> async (fadeOutBy mempty getDevice ours end 0.01)
      takeMVar lost
      cancel fading
  pure (changes cmds)

spec :: Spec
spec = describe "Heos.Operations" $ do
  describe "commands going out" $ do
    it "setVolume becomes player/set_volume for the configured player" $ do
      (_, cmds) <- withLive replyTo (doing (setVolume 7))
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=7")]

    it "volumeUp and volumeDown carry the step" $ do
      (_, cmds) <- withLive replyTo (doing (volumeUp 2 >> volumeDown 3))
      sent cmds `shouldBe` [("player/volume_up", "pid=1&step=2"), ("player/volume_down", "pid=1&step=3")]

    it "play, pause and stop render the state" $ do
      (_, cmds) <- withLive replyTo (doing (play >> pause >> stop))
      sent cmds `shouldBe` [("player/set_play_state", "pid=1&state=play"), ("player/set_play_state", "pid=1&state=pause"), ("player/set_play_state", "pid=1&state=stop")]

    -- Mute is a switch of its own on the device, not volume 0: the level
    -- survives it, and the device toggles it in one command.
    it "mute becomes player/toggle_mute, and does not set the volume" $ do
      (_, cmds) <- withLive replyTo (doing toggleMute)
      sent cmds `shouldBe` [("player/toggle_mute", "pid=1")]

    it "clearQueue becomes player/clear_queue for the configured player" $ do
      (_, cmds) <- withLive replyTo (doing clearQueue)
      sent cmds `shouldBe` [("player/clear_queue", "pid=1")]

    it "setPlayMode sends repeat and shuffle together" $ do
      (_, cmds) <- withLive replyTo (doing (setPlayMode RepeatOne On))
      sent cmds `shouldBe` [("player/set_play_mode", "pid=1&repeat=on_one&shuffle=on")]

    it "getPlayMode answers from the cache" $ do
      (mode, cmds) <- withLive replyTo (doing getPlayMode)
      mode `shouldBe` (RepeatOff, Off)
      cmds `shouldBe` []

    -- Easy to swap, and nothing but a test would notice.
    it "playNext and playPrevious are not mixed up" $ do
      (_, cmds) <- withLive replyTo (doing (next >> prev))
      map fst (sent cmds) `shouldBe` ["player/play_next", "player/play_previous"]

    it "queueLast of a track sends sid, cid, mid and the mode" $ do
      (_, cmds) <- withLive replyTo (doing (queueLast [PlayTrack (SourceId 10) (ContainerId "SEARCHED_TRACKS-x") (MediaId "5")]))
      sent cmds `shouldBe` [("browse/add_to_queue", "pid=1&sid=10&cid=SEARCHED_TRACKS-x&mid=5&aid=3")]

    it "queueLast of a container sends sid and cid, no mid" $ do
      (_, cmds) <- withLive replyTo (doing (queueLast [PlayContainer (SourceId 10) (ContainerId "77")]))
      sent cmds `shouldBe` [("browse/add_to_queue", "pid=1&sid=10&cid=77&aid=3")]

    -- Each one lands right after the playing track, so to end up as a, b
    -- they go out as b, a.
    it "queueNext sends the last item first" $ do
      let item n = PlayContainer (SourceId 10) (ContainerId n)
      (_, cmds) <- withLive replyTo (doing (queueNext [item "a", item "b"]))
      map snd (sent cmds) `shouldBe` ["pid=1&sid=10&cid=b&aid=2", "pid=1&sid=10&cid=a&aid=2"]

    -- What the device answered on a bare album_id as cid: the refusal must
    -- reach the caller as the device's own eid and text, not as a quiet ().
    it "a refused playAll throws the device's error" $ do
      let refused = scripted [("browse/add_to_queue", failReply "browse/add_to_queue" "eid=14&text=cannot play")]
      withLive refused (doing (playAll [PlayContainer (SourceId 10) (ContainerId "443242286")]))
        `shouldThrow` (== Refused (Just 14) (Just "cannot play"))

    -- The first replaces the queue and starts, the rest line up behind it.
    it "playAll replaces the queue with the first item and appends the rest" $ do
      let item n = PlayContainer (SourceId 10) (ContainerId n)
      (_, cmds) <- withLive replyTo (doing (playAll [item "a", item "b", item "c"]))
      map snd (sent cmds) `shouldBe` ["pid=1&sid=10&cid=a&aid=4", "pid=1&sid=10&cid=b&aid=3", "pid=1&sid=10&cid=c&aid=3"]

    it "playAll of nothing sends nothing and says it did not start" $ do
      (started, cmds) <- withLive replyTo (doing (playAll []))
      started `shouldBe` False
      cmds `shouldBe` []

  -- 'play' answers when the music plays, not when the command went out.
  describe "play waits for the music" $ do
    it "on a paused device, until the device says it plays" $ do
      let device sendEvent line =
            when (commandPath line == "player/set_play_state")
              $ void . forkIO
              $ threadDelay 200000 >> sendEvent (eventLine "player_state_changed" "pid=1&state=play")
      began <- getMonotonicTime
      (started, _) <- withFakeDeviceAfter device Nothing replyTo (withLiveState (\l -> l{playState = Pause}) >=> doing play)
      ended <- getMonotonicTime
      started `shouldBe` True
      (ended - began) `shouldSatisfy` (>= 0.19)

    -- No event comes from a device that plays already: waiting for one
    -- would take the whole 25 seconds and end in False.
    it "on a device that plays already, answers at once" $ do
      let silent _ _ = pure ()
      result <- timeout 2000000 (withFakeDeviceAfter silent Nothing replyTo (doing play))
      fmap fst result `shouldBe` Just True

  -- The cached volume is 15.
  describe "fadeOut" $ do
    it "steps down to silence, stops, and puts the volume back" $ do
      (_, cmds) <- withLive replyTo (doing (fadeOut 0.15))
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping, level 15]

    it "takes the time it is given" $ do
      began <- getMonotonicTime
      _ <- withLive replyTo (doing (fadeOut 0.3))
      ended <- getMonotonicTime
      (ended - began) `shouldSatisfy` (>= 0.29)

    -- The music has gone silent and still plays: the volume put back now
    -- would wake the sleeper up.
    it "stays silent when the device refuses to stop" $ do
      let refused = scripted [("player/set_play_state", failReply "player/set_play_state" "eid=7&text=Command couldn't be executed")]
      (_, cmds) <- withLive refused $ \d ->
        doing (fadeOut 0.01) d `shouldThrow` (== Refused (Just 7) (Just "Command couldn't be executed"))
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping]

    it "stays silent while the device is too busy to stop, and tries again" $ do
      let -- Fails the first stop only: that one is command 32.
          reply line = if "state=stop&SEQUENCE=32" `BS.isInfixOf` line then failReply "player/set_play_state" "eid=13&text=Processing previous command" else replyTo line
      (_, cmds) <- withLive reply (doing (fadeOut 0.01))
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping, stopping, level 15]

    -- Told 0 the device says "busy" and stays at 1. Nobody has turned it up
    -- from 0 to 1: the 15 has to come back.
    it "puts the volume back when the device was too busy for the last step" $ do
      (_, cmds) <- withLive (tooBusyFor [0]) (doing (fadeOut 0.01))
      last (changes cmds) `shouldBe` level 15

    it "puts the volume back when the device was too busy for the last three steps" $ do
      (_, cmds) <- withLive (tooBusyFor [2, 1, 0]) (doing (fadeOut 0.01))
      last (changes cmds) `shouldBe` level 15

    -- The user turns the volume from 9 down to 3 while the music fades.
    it "goes on from a volume turned down meanwhile, and puts back that one" $ do
      (_, cmds) <- turnedDown (doing (fadeOut 0.01))
      changes cmds `shouldBe` map level [14, 13 .. 9] <> map level [2, 1, 0] <> [stopping, level 3]

    it "puts the volume back when it is cancelled half way" $ do
      reached <- newEmptyMVar
      let watching _ line = when (levelOf line == Just 9) $ putMVar reached ()
      (_, cmds) <- withFakeDeviceAfter watching Nothing replyTo $ \d -> do
        fading <- async (doing (fadeOut 1.5) d)
        takeMVar reached
        cancel fading
      changes cmds `shouldBe` map level [14, 13 .. 9] <> [level 15]

    -- Cancelled right after somebody turned it down to 3: 15 would be loud.
    it "puts back what somebody chose, when cancelled before it could notice" $ do
      (_, cmds) <- turnedDown $ \d -> do
        fading <- async (doing (fadeOut 1.5) d)
        waitUntilVolume 3 d
        cancel fading
      changes cmds `shouldBe` map level [14, 13 .. 9]

    -- The music is down to 0 and about to stop. The user says "no, go on":
    -- turns it up to 5 by hand and cancels the timer. 15 would be loud.
    it "leaves a volume that somebody has turned up, when cancelled" $ do
      reached <- newEmptyMVar
      let watching _ line = when (levelOf line == Just 0) $ putMVar reached ()
      (_, cmds) <- withFakeDeviceAfter watching Nothing replyTo $ \d -> do
        fading <- async (doing (fadeOut 3) d)
        takeMVar reached
        _ <- at 5 d
        cancel fading
      changes cmds `shouldBe` map level [14, 13 .. 0]

    -- Nobody cancels anything here: somebody only turns the volume up from 0
    -- to 5, right before the music is stopped.
    it "leaves a volume that somebody has turned up at the last moment" $ do
      device <- newEmptyMVar
      let turning _ line = when (levelOf line == Just 0) $ readMVar device >>= void . at 5
      (_, cmds) <- withFakeDeviceAfter turning Nothing replyTo (\d -> putMVar device d >> doing (fadeOut 0.01) d)
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping]

    -- It is at 0 and says 4 once more. Nobody has touched it: a second later
    -- it says 0, and the 15 has to come back.
    it "puts the volume back on a device that is slow to tell its volume" $ do
      device <- newEmptyMVar
      let slow _ line
            | "state=stop" `BS.isInfixOf` line = readMVar device >>= void . at 4
            | commandPath line == "player/get_volume" = do
                d <- readMVar device
                now <- readTVarIO d.state
                when (now.live.playState == Stop) . void $ at 0 d
            | otherwise = pure ()
      (_, cmds) <- withFakeDeviceAfter slow Nothing replyTo (\d -> putMVar device d >> doing (fadeOut 0.01) d)
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping, level 15]

    -- The music has stopped, and the volume waits for its turn to be put
    -- back: another command is on the wire. Right then the timer is
    -- cancelled.
    it "puts the volume back even when cancelled while it waits for its turn" $ do
      stopped <- newEmptyMVar
      device <- newEmptyMVar
      let crowded _ line = when (commandPath line == "player/set_play_state") $ putMVar stopped ()
          crowd = do
            lock <- (.heos.state.sendLock) <$> takeMVar device
            forever $ withMVar lock (const (threadDelay 50_000))
      (_, cmds) <- withAsync crowd $ \_ -> withFakeDeviceAfter crowded Nothing replyTo $ \d -> do
        fading <- async (doing (fadeOut 0.01) d)
        putMVar device d
        takeMVar stopped
        threadDelay 10_000
        cancel fading
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping, level 15]

    -- The device is gone quiet at the very end. The last command must give
    -- up in time like any other: it holds the lock all commands wait for.
    it "gives up when the device does not answer the last command" $ do
      let quiet line = if dropSeq (commandQuery line) == "pid=1&level=15" then "" else replyTo line
      ended <- timeout 4000000 . withLive quiet $ \d -> do
        doing (fadeOut 0.01) d `shouldThrow` (== NoReply)
        doing (setVolume 7) d
      fmap (last . sent . snd) ended `shouldBe` Just (level 7)

    it "changes nothing when no music plays" $ do
      (_, cmds) <- withLive replyTo (withLiveState (\l -> l{playState = Pause}) >=> doing (fadeOut 0.01))
      changes cmds `shouldBe` []

    it "at volume 0 only stops" $ do
      (_, cmds) <- withLive replyTo (withLiveState (\l -> l{volume = 0}) >=> doing (fadeOut 0.01))
      changes cmds `shouldBe` [stopping]

    -- Some devices round: told 14, this one says 13. Nobody has touched it.
    it "does not take a rounded volume for somebody at the knob" $ do
      device <- newEmptyMVar
      let odd' n = if even n then max 0 (n - 1) else n
          rounding _ line = forM_ (levelOf line) $ \n -> readMVar device >>= at (odd' n)
      (_, cmds) <- withFakeDeviceAfter rounding Nothing replyTo (\d -> putMVar device d >> doing (fadeOut 0.01) d)
      last (changes cmds) `shouldBe` level 15

  -- The sleep timer's fade: it goes on after a dropped connection. Most of
  -- these wait a second or two for a device that does not answer.
  describe "fadeOutBy" . parallel $ do
    it "waits for a device that is away, then fades the music out" $ do
      (spy, seen) <- capturing
      (_, cmds) <- withLive replyTo $ \d -> do
        getDevice <- inTurn [throwIO Unavailable, throwIO Unavailable, pure d]
        soon >>= \end -> fadeOutBy spy getDevice ours end 0.01 `shouldReturn` True
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping, level 15]
      length . complaints <$> seen `shouldReturn` 1

    it "does not repeat a command the device refuses" $ do
      let refusing = scripted [("player/set_volume", failReply "player/set_volume" "eid=9&text=Out of range")]
      (_, cmds) <- withLive refusing $ \d ->
        (soon >>= \end -> fadeOutBy mempty (pure d) ours end 0.01) `shouldThrow` (== Refused (Just 9) (Just "Out of range"))
      changes cmds `shouldBe` [level 14]

    it "goes on where the connection broke, and puts back the volume from before" $
      broken [9] (at 10) `shouldReturn` (True, map level [8, 7 .. 0] <> [stopping, level 15])

    -- The link broke at 9, and the user has turned the volume down to 3 before
    -- it was back. The next step is 2: an 8 would be louder than that.
    it "goes on from a volume somebody has turned down during the break" $
      broken [9] (at 3) `shouldReturn` (True, map level [2, 1, 0] <> [stopping, level 3])

    it "only puts the volume back when the music has stopped meanwhile" $
      broken [9] (idle >=> at 10) `shouldReturn` (True, [level 15])

    -- The music is off, and the link breaks before the volume is back. The
    -- user starts it again by hand: the timer has done its part.
    it "does not stop the music twice" $
      broken [15] (at 0) `shouldReturn` (True, [level 15])

    -- From 9 the user turns the knob down to 3, then the link breaks.
    it "remembers after a break what somebody chose before it" $ do
      (_, cmds) <- withLive replyTo $ \second -> do
        _ <- at 2 second
        turnedDownThen (silentOn [2]) $ \first -> do
          getDevice <- inTurn [pure first, pure second]
          soon >>= \end -> fadeOutBy mempty getDevice ours end 0.01 `shouldReturn` True
      changes cmds `shouldBe` [level 1, level 0, stopping, level 3]

    -- The link broke before the first step. The user has turned the volume
    -- down and paused the music while the connection was made anew.
    it "raises nothing when it has not lowered anything" $
      broken [14] (idle >=> at 2) `shouldReturn` (True, [])

    -- The music is off, the link breaks before the volume is back, and the
    -- user turns the music on again, quietly. 15 would be a shock.
    it "leaves the volume alone when somebody listens again" $
      broken [15] (at 5) `shouldReturn` (True, [])

    -- The link broke at the stop. The device that comes next says "stopped",
    -- and only then the user turns the music on again, at 5.
    it "leaves the volume alone when somebody listens again right after it was asked what plays" $ do
      (_, cmds) <- somebodySets 5 "player/get_play_state" $ \second -> do
        _ <- (idle >=> at 0) second
        withLive (scripted [("player/set_play_state", "")]) $ \first -> do
          getDevice <- inTurn [pure first, pure second]
          soon >>= \end -> fadeOutBy mempty getDevice ours end 0.01 `shouldReturn` True
      changes cmds `shouldBe` []

    -- The connection comes back with the kitchen, at 5. The timer, and the
    -- 15, are the bedroom's.
    it "leaves another player alone after a broken fade" $
      broken [9] kitchen `shouldThrow` isUnavailable

    it "leaves another player alone when it is there from the start" $ do
      (_, cmds) <- withLive replyTo $ \d -> do
        _ <- kitchen d
        (soon >>= \end -> fadeOutBy mempty (pure d) ours end 0.01) `shouldThrow` isUnavailable
      changes cmds `shouldBe` []

    -- For an hour if need be, and not once loud.
    it "stays silent for as long as the device will not stop" $ do
      let busy = scripted [("player/set_play_state", failReply "player/set_play_state" "eid=13&text=Processing previous command")]
      (_, cmds) <- withLive busy $ \d ->
        soon >>= \end -> fadeOutBy mempty (pure d) ours end 0.01 `shouldReturn` False
      let (fading, stops) = splitAt 15 (changes cmds)
      fading `shouldBe` map level [14, 13 .. 0]
      length stops `shouldSatisfy` (> 1)
      stops `shouldSatisfy` all (== stopping)

    -- The device was asked in time and answered too late.
    it "changes nothing when it is too late" $ do
      let slow _ line = when (commandPath line == "player/get_play_state") $ threadDelay 400_000
      (_, cmds) <- withFakeDeviceAfter slow Nothing replyTo $ \d -> do
        end <- addUTCTime 0.2 <$> getCurrentTime
        fadeOutBy mempty (pure d) ours end 0.01 `shouldReturn` False
      changes cmds `shouldBe` []

    -- The laptop was shut at 11 and opened the next evening. Somebody is
    -- listening: neither silence nor a sudden 15.
    it "leaves the music and the volume alone when it slept half way" $ do
      let asleep _ line = when (levelOf line == Just 11) $ threadDelay 700_000
      (_, cmds) <- withFakeDeviceAfter asleep Nothing replyTo $ \d -> do
        end <- addUTCTime 0.6 <$> getCurrentTime
        fadeOutBy mempty (pure d) ours end 0.01 `shouldReturn` False
      changes cmds `shouldBe` map level [14, 13, 12, 11]

    -- The stop was sent in time, and the device took its time over it.
    it "puts the volume back when the music stops a little too late" $ do
      device <- newEmptyMVar
      let slowAtTheEnd _ line = when (commandPath line == "player/get_volume") $ do
            now <- readMVar device >>= atomically . readTVar . (.state)
            when (now.live.volume == 0) $ threadDelay 700_000
      (_, cmds) <- withFakeDeviceAfter slowAtTheEnd Nothing replyTo $ \d -> do
        putMVar device d
        end <- addUTCTime 0.6 <$> getCurrentTime
        fadeOutBy mempty (pure d) ours end 0.01 `shouldReturn` True
      changes cmds `shouldBe` map level [14, 13 .. 0] <> [stopping, level 15]

    -- The amplifier says "stopped" after 2 ms and plays on for 0.4 s. The
    -- 15 must not come into that: somebody has just fallen asleep.
    it "puts the volume back only when the music is really off" $
      stoppingAfter 400_000 `shouldReturn` ([Stop], map level [14, 13 .. 0] <> [stopping, level 15])

    -- No such device is known. But if one says "stopped" and plays on, the 15
    -- would bring the music back loud, over somebody asleep.
    it "stays silent when the device says that it has stopped and plays on" $ do
      (played, cmds) <- stoppingAfter 60_000_000
      played `shouldBe` []
      take 16 cmds `shouldBe` map level [14, 13 .. 0] <> [stopping]
      drop 16 cmds `shouldSatisfy` all (== stopping)

    it "stops trying once it is too late" $ do
      end <- addUTCTime 0.5 <$> getCurrentTime
      timeout 5_000_000 (fadeOutBy mempty (throwIO Unavailable) ours end 0.01) `shouldThrow` isUnavailable

    -- Cancelled between two attempts, while there is no connection: the
    -- volume is put back on the device that comes next, if it is the one.
    it "puts the volume back when it is cancelled after a break" $
      cancelledAfterBreak (at 9) `shouldReturn` [level 15]

    -- The kitchen is at 9, where the bedroom's fade broke: only its name
    -- tells that the 15 is not for it.
    it "leaves another player alone when it is cancelled after a break" $
      cancelledAfterBreak (kitchen >=> at 9) `shouldReturn` []

    -- The first attempt to put the volume back finds the device busy, the
    -- second one, a second later, does not.
    it "puts the volume back when it is cancelled while the device is busy" $ do
      reached <- newEmptyMVar
      let busy = scripted [("player/get_volume", failReply "player/get_volume" "eid=13&text=Processing previous command")]
          watching _ line = when (levelOf line == Just 9) $ putMVar reached ()
      ((_, refused), cmds) <- withFakeDeviceAfter watching Nothing replyTo $ \d ->
        withLive busy $ \sameButBusy -> do
          getDevice <- inTurn [pure d, pure sameButBusy, pure d]
          fading <- soon >>= \end -> async (fadeOutBy mempty getDevice ours end 3)
          takeMVar reached
          cancel fading
      map fst (sent refused) `shouldBe` ["player/get_volume"]
      changes cmds `shouldBe` map level [14, 13 .. 9] <> [level 15]

  -- Found on the real amplifier: it answers add_to_queue with success in
  -- 2 ms, puts the album in place some 0.8 s later and then sends
  -- player_queue_changed. A second add_to_queue in between, even 0.3 s
  -- after the first, restarts its HEOS module: the link drops, the queue
  -- is not replaced, nothing plays. So each item waits for the event.
  describe "the queue settles before the next command" $ do
    it "the second item is sent only after the device said the first is in place" $ do
      seen <- newIORef []
      let note x = atomicModifyIORef' seen (\xs -> (x : xs, ()))
          -- A device that takes 0.2 s over each item, and says something
          -- else meanwhile: that other event must not be taken for it.
          slow sendEvent line = when (commandPath line == "browse/add_to_queue") $ do
            note ("asked " <> dropSeq (commandQuery line))
            sendEvent (eventLine "player_state_changed" "pid=1&state=stop")
            void . forkIO $ do
              threadDelay 200000
              note ("in place " <> dropSeq (commandQuery line))
              sendEvent (eventLine "player_queue_changed" "pid=1")
              -- Without this playAll would wait its whole 25 seconds.
              sendEvent (eventLine "player_state_changed" "pid=1&state=play")
          item n = PlayContainer (SourceId 10) (ContainerId n)
      _ <- withFakeDeviceAfter slow Nothing replyTo (doing (playAll [item "a", item "b"]))
      (reverse <$> readIORef seen)
        `shouldReturn` [ "asked pid=1&sid=10&cid=a&aid=4" :: ByteString
                       , "in place pid=1&sid=10&cid=a&aid=4"
                       , "asked pid=1&sid=10&cid=b&aid=3"
                       , "in place pid=1&sid=10&cid=b&aid=3"
                       ]

    it "holds a concurrent addition until the first queue change" $ do
      requests <- newEmptyMVar
      let device sendEvent line =
            when (commandPath line == "browse/add_to_queue") $
              putMVar requests (dropSeq (commandQuery line), sendEvent (eventLine "player_queue_changed" "pid=1"))
          add env cid = doing (queueLast [PlayContainer (SourceId 10) (ContainerId cid)]) env
          nextChange = snd <$> takeMVar requests
      -- The fake has replied with success, but we control when each change arrives.
      let runBoth env = withAsync (add env "a") $ \first -> do
            settleFirst <- nextChange
            withAsync (add env "b") $ \second -> do
              timeout 200000 (fst <$> takeMVar requests) `shouldReturn` Nothing
              settleFirst
              settleSecond <- nextChange
              settleSecond
              wait first >> wait second
      -- Finish before the three-second fallback can mask a missing event.
      result <- timeout 2000000 (withFakeDeviceAfter device Nothing replyTo runBoth)
      fmap fst result `shouldBe` Just ()

    -- "Play Kind of Blue", Esc, "play Blue Train": the first album is on its
    -- way into the queue, and the second one must not come before it is there.
    it "holds the next addition even when the one before it was cancelled" $ do
      requests <- newEmptyMVar
      let device sendEvent line =
            when (commandPath line == "browse/add_to_queue") $
              putMVar requests (dropSeq (commandQuery line), sendEvent (eventLine "player_queue_changed" "pid=1"))
          add env cid = doing (queueLast [PlayContainer (SourceId 10) (ContainerId cid)]) env
      result <- timeout 2_000_000 . withFakeDeviceAfter device Nothing replyTo $ \env -> do
        first <- async (add env "a")
        (_, settleFirst) <- takeMVar requests
        cancel first
        withAsync (add env "b") $ \second -> do
          timeout 200_000 (fst <$> takeMVar requests) `shouldReturn` Nothing
          settleFirst
          (_, settleSecond) <- takeMVar requests
          settleSecond
          wait second
      fmap fst result `shouldBe` Just ()

    -- The event may be lost, or events may be off. After the command
    -- timeout the dangerous second is long over: go on, do not fail.
    it "a device that never says so does not stop the rest" $ do
      let silent _ _ = pure ()
          item n = PlayContainer (SourceId 10) (ContainerId n)
      (_, cmds) <- withFakeDeviceAfter silent Nothing replyTo (doing (queueLast [item "a", item "b"]))
      map snd (sent cmds) `shouldBe` ["pid=1&sid=10&cid=a&aid=3", "pid=1&sid=10&cid=b&aid=3"]

    -- Measured on the amplifier: after "replace and play" the old track
    -- stops at once and the new one starts about a second later, while
    -- the rest of the list is still being queued. playAll listens
    -- from before the first command, so that start is not missed.
    it "playAll hears a start that came while the rest was being queued" $ do
      let device sendEvent line = when (commandPath line == "browse/add_to_queue") $ do
            let first = "aid=4" `BS.isInfixOf` line
            when first $ sendEvent (eventLine "player_state_changed" "pid=1&state=stop")
            sendEvent (eventLine "player_queue_changed" "pid=1")
            when first $ sendEvent (eventLine "player_state_changed" "pid=1&state=play")
          item n = PlayContainer (SourceId 10) (ContainerId n)
      (playing, cmds) <- withFakeDeviceAfter device Nothing replyTo (doing (playAll [item "a", item "b", item "c"]))
      playing `shouldBe` True
      length (sent cmds) `shouldBe` 3

    -- Another player in the house starting its music is not ours starting.
    -- Checked on the queue event, where the wait is short.
    it "an event of another player is not taken for ours" $ do
      let other sendEvent line = when (commandPath line == "browse/add_to_queue") $ do
            sendEvent (eventLine "player_queue_changed" "pid=2")
            void . forkIO $ threadDelay 200000 >> sendEvent (eventLine "player_queue_changed" "pid=1")
          item = PlayContainer (SourceId 10) (ContainerId "a")
      began <- getMonotonicTime
      _ <- withFakeDeviceAfter other Nothing replyTo (doing (queueLast [item]))
      ended <- getMonotonicTime
      (ended - began) `shouldSatisfy` (>= 0.19)

    -- A refusal is the answer: there is nothing to wait for after it.
    it "a refused item is not waited for" $ do
      let refused = scripted [("browse/add_to_queue", failReply "browse/add_to_queue" "eid=14&text=cannot play")]
          silent _ _ = pure ()
      started <- newIORef (0 :: Int)
      _ <- forkIO (threadDelay 500000 >> atomicModifyIORef' started (const (1, ())))
      withFakeDeviceAfter silent Nothing refused (doing (queueLast [PlayContainer (SourceId 10) (ContainerId "x")]))
        `shouldThrow` (== Refused (Just 14) (Just "cannot play"))
      readIORef started `shouldReturn` 0

  -- The queue is not cached: each look asks the device, and the whole
  -- queue comes back (no range), decoded from what the device sends.
  describe "queue" $ do
    it "showQueue asks the device for the whole queue and decodes it" $ do
      queue <- ourFixture "get_queue.json"
      (items, cmds) <- withLive (scripted [("player/get_queue", queue)]) (doing showQueue)
      sent cmds `shouldBe` [("player/get_queue", "pid=1")]
      length items `shouldBe` 75
      map (.song) (take 2 items) `shouldBe` ["Heaven's Gonna Burn Your Eyes", "Facing East"]
      map (.qid) (take 2 items) `shouldBe` [QueueId 1, QueueId 2]

    -- As the device does it: at most 100 tracks at a time, "count" says
    -- how many there are, and a range that starts at the end is refused.
    it "showQueue asks for a long queue in parts" $ do
      let ask total = withLive (longQueue total) (doing showQueue)
          ranges = map snd . sent . snd
          ids (items, _) = [n | QueueId n <- map (.qid) items]
      long <- ask 250
      ids long `shouldBe` [1 .. 250]
      ranges long `shouldBe` ["pid=1", "pid=1&range=99,198", "pid=1&range=198,297"]
      exact <- ask 199
      ids exact `shouldBe` [1 .. 199]
      ranges exact `shouldBe` ["pid=1", "pid=1&range=99,198"]

    it "showQueue stops when the device has no more, whatever it promised" $ do
      let emptyAfter line
            | "range=" `BS.isInfixOf` line = "{\"heos\": {\"command\": \"player/get_queue\", \"result\": \"success\", \"message\": \"pid=1&returned=0&count=250\"}, \"payload\": []}\r\n"
            | otherwise = longQueue 250 line
      (items, _) <- withLive emptyAfter (doing showQueue)
      length items `shouldBe` 100

    -- Somebody took out the first track after 100 of 250 were read: the
    -- device counts anew from there, and track 101 would be missed.
    it "showQueue reads again a queue that changed in the middle" $ do
      let changing line = longQueue (if number line == 0 then 250 else 249) line
      (items, cmds) <- withLive changing (doing showQueue)
      [n | QueueId n <- map (.qid) items] `shouldBe` [1 .. 249]
      map snd (sent cmds) `shouldBe` ["pid=1", "pid=1&range=99,198", "pid=1", "pid=1&range=99,198", "pid=1&range=198,297"]

    -- The number of tracks is the same, but they are others: 100 is not the
    -- last one read any more.
    it "showQueue notices tracks that moved, by the last one it has read" $ do
      let moved line = if number line == 1 then longQueue 250 "range=100,199" else longQueue 250 line
      (items, _) <- withLive moved (doing showQueue)
      [n | QueueId n <- map (.qid) items] `shouldBe` [1 .. 250]

    it "showQueue does not pass off a half for a queue that never stands still" $ do
      let restless line = longQueue (200 + number line) line
      withLive restless (doing showQueue) `shouldThrow` isUnreadable

    it "showQueue takes what there is when the device promises more, twice the same" $ do
      let shy line
            | "range=" `BS.isInfixOf` line = failReply "player/get_queue" "eid=9&text=Out of range"
            | otherwise = longQueue 250 line
      (items, _) <- withLive shy (doing showQueue)
      length items `shouldBe` 100

    it "showQueue still fails when the device refuses the queue itself" $ do
      let refusing = scripted [("player/get_queue", failReply "player/get_queue" "eid=9&text=Out of range")]
      withLive refusing (doing showQueue) `shouldThrow` (== Refused (Just 9) (Just "Out of range"))

    -- Any other refusal says nothing about the length: 100 tracks passed
    -- off as the whole queue would be a lie.
    it "showQueue fails when a later part is refused for another reason" $ do
      let busy line
            | "range=" `BS.isInfixOf` line = failReply "player/get_queue" "eid=13&text=Processing previous command"
            | otherwise = longQueue 250 line
      withLive busy (doing showQueue) `shouldThrow` (== Refused (Just 13) (Just "Processing previous command"))

    -- The specification promises ranges in browse for favourites only: a
    -- device that ignores them gives the first part again and again.
    it "showQueue does not repeat a part when the device ignores the range" $ do
      (items, _) <- withLive (const (longQueue 250 "")) (doing showQueue)
      length items `shouldBe` 100

    it "showQueue does not repeat tracks when the parts differ in length" $ do
      let ignoring line = if "range=" `BS.isInfixOf` line then longQueue 250 "" else longQueue 50 line `counting` 250
      (items, _) <- withLive ignoring (doing showQueue)
      length items `shouldBe` 50

    -- The example of a get_queue reply in the specification has no count.
    it "showQueue reads a long queue to the end when the device does not say how long it is" $ do
      (items, _) <- withLive (\line -> withoutCount (longQueue 250 line)) (doing showQueue)
      length items `shouldBe` 250

    -- Without it, one more part would be asked for, to see that it is empty.
    it "showQueue remembers the count of the first part when a later one has none" $ do
      let part line = if "range=" `BS.isInfixOf` line then withoutCount (longQueue 199 line) else longQueue 199 line
      (items, cmds) <- withLive part (doing showQueue)
      length items `shouldBe` 199
      map snd (sent cmds) `shouldBe` ["pid=1", "pid=1&range=99,198"]

    -- The other way round: only a later part says how long the list is.
    it "showQueue takes the count from a later part when the first has none" $ do
      let part line = if "range=" `BS.isInfixOf` line then longQueue 250 line else withoutCount (longQueue 250 line)
      (items, cmds) <- withLive part (doing showQueue)
      [n | QueueId n <- map (.qid) items] `shouldBe` [1 .. 250]
      map snd (sent cmds) `shouldBe` ["pid=1", "pid=1&range=99,198", "pid=1&range=198,297"]

    -- Always 250 tracks, and each time others: two parts that do not fit are
    -- not the same answer twice.
    it "showQueue does not pass off a half when each part is out of place in its own way" $ do
      let shuffled line
            | "range=" `BS.isInfixOf` line = longQueue 250 ("range=" <> BC.pack (show (100 + number line)) <> ",200")
            | otherwise = longQueue 250 line
      withLive shuffled (doing showQueue) `shouldThrow` isUnreadable

    -- Fifty times the same track, without a count: each part begins with the
    -- last one read, and nothing ever comes to an end.
    it "showQueue comes to an end with a part that begins and ends with the same track" $ do
      let track = "{\"song\": \"s\", \"album\": \"a\", \"artist\": \"b\", \"image_url\": \"\", \"qid\": 1, \"mid\": \"1\", \"album_id\": \"2\"}"
          same _ = "{\"heos\": {\"command\": \"player/get_queue\", \"result\": \"success\", \"message\": \"pid=1\"}, \"payload\": [" <> BS.intercalate "," (replicate 50 track) <> "]}\r\n"
      result <- timeout 2_000_000 (withLive same (doing showQueue))
      (length . fst <$> result) `shouldBe` Just 50

    -- No count, and the same second part again and again, whatever is asked.
    it "showQueue comes to an end with a device that repeats a part" $ do
      let stuck line = withoutCount (if "range=" `BS.isInfixOf` line then longQueue 250 "range=99,198" else longQueue 250 line)
      result <- timeout 2_000_000 (withLive stuck (doing showQueue))
      (length . fst <$> result) `shouldSatisfy` maybe False (< 250)

    it "a queue reply without payload is Unreadable" $
      withLive replyTo (doing showQueue) `shouldThrow` isUnreadable

  -- Stage 30's check: "what plays" is answered at once, from the cache the
  -- tracker keeps, and the device is not asked.
  describe "playlists" $ do
    let listing entries = scripted [("browse/browse", "{\"heos\": {\"command\": \"browse/browse\", \"result\": \"success\", \"message\": \"sid=1025&returned=1&count=1\"}, \"payload\": [" <> entries <> "]}\r\n")]
        evening = Playlist{name = "Evening", cid = ContainerId "1112808", target = PlayContainer (SourceId 1025) (ContainerId "1112808")}

    it "saveQueueAsPlaylist sends the name" $ do
      (_, cmds) <- withLive replyTo (doing (saveQueueAsPlaylist "Evening"))
      sent cmds `shouldBe` [("player/save_queue", "pid=1&name=Evening")]

    it "getPlaylists asks the device, and each can be played and deleted" $ do
      (playlists, cmds) <- withLive (listing "{\"container\": \"yes\", \"type\": \"playlist\", \"cid\": \"1112808\", \"playable\": \"yes\", \"name\": \"Evening\", \"image_url\": \"\"}") (doing getPlaylists)
      playlists `shouldBe` [evening]
      sent cmds `shouldBe` [("browse/browse", "sid=1025")]

    it "getPlaylists is empty when nothing is saved" $ do
      (playlists, _) <- withLive (listing "") (doing getPlaylists)
      playlists `shouldBe` []

    -- Without an id a playlist can be neither played nor deleted: better
    -- an error than a line quietly missing.
    it "getPlaylists fails on a playlist without an id" $
      withLive (listing "{\"type\": \"playlist\", \"name\": \"Evening\"}") (doing getPlaylists)
        `shouldThrow` isUnreadable

    -- 101 playlists on a device that gives the first hundred whatever it is
    -- asked. The one that is missing may have the name of one to delete.
    it "getPlaylists does not pass off a part for the whole" $
      withLive (const (longShelf 101 "")) (doing getPlaylists) `shouldThrow` isUnreadable

    -- It says that there are 150, and after the hundredth nothing more comes.
    it "getPlaylists does not take the end of what it gets for the end of the list" $
      withLive (\line -> longShelf 100 line `counting` 150) (doing getPlaylists) `shouldThrow` isUnreadable

    -- Of 101 playlists the first one is deleted and a new one saved, right
    -- after a hundred were read. There are 101 again, but the 101st is now in
    -- the place of the hundredth, and would be missed.
    it "getPlaylists reads again when one has gone and another has come" $ do
      let from line = maybe 0 fst (BC.readInt (BS.drop 6 (snd (BS.breakSubstring "range=" line))))
          changing line
            | number line == 0 = longShelf 101 line
            | otherwise = longShelf 102 ("range=" <> BC.pack (show (from line + 1))) `counting` 101
      (playlists, _) <- withLive changing (doing getPlaylists)
      map (.cid) playlists `shouldBe` [ContainerId (T.pack (show n)) | n <- [2 .. 102 :: Int]]

    it "getPlaylists asks for a long list in parts" $ do
      (playlists, cmds) <- withLive (longShelf 101) (doing getPlaylists)
      map (.cid) playlists `shouldBe` [ContainerId (T.pack (show n)) | n <- [1 .. 101 :: Int]]
      map snd (sent cmds) `shouldBe` ["sid=1025", "sid=1025&range=99,198"]

    it "deletePlaylist sends the playlist's id" $ do
      (_, cmds) <- withLive replyTo (doing (deletePlaylist evening))
      sent cmds `shouldBe` [("browse/delete_playlist", "sid=1025&cid=1112808")]

  describe "queries answered from the cache" $ do
    it "getVolume comes from the cache, no command sent" $ do
      (v, cmds) <- withLive replyTo (doing getVolume)
      v `shouldBe` 15
      cmds `shouldBe` []

    it "getMute comes from the cache, no command sent" $ do
      (m, cmds) <- withLive replyTo (doing getMute)
      m `shouldBe` Off
      cmds `shouldBe` []

    it "getPlayState comes from the cache, no command sent" $ do
      (s, cmds) <- withLive replyTo (doing getPlayState)
      s `shouldBe` Play
      cmds `shouldBe` []

    it "getNowPlaying comes from the cache, no command sent" $ do
      (t, cmds) <- withLive replyTo (doing getNowPlaying)
      t `shouldBe` Nothing
      cmds `shouldBe` []

    it "getPlayers and getSources come from the catalogue, no command sent" $ do
      ((ps, ss), cmds) <- withLive replyTo (doing ((,) <$> getPlayers <*> getSources))
      map (.name) ps `shouldBe` ["Marantz MODEL 60n"]
      length ss `shouldBe` 11
      cmds `shouldBe` []

  describe "replies coming back" $ do
    -- A reply the handler cannot make sense of is Unreadable, not a
    -- silent default: here the device answered the search without results.
    it "a reply without payload where one is expected is Unreadable" $
      withLive replyTo (doing (search TrackKind "x")) `shouldThrow` isUnreadable

  describe "search" $ do
    -- Where a search can go is known since start-up: in the recorded
    -- catalogue only Tidal is available, signed in and lists the criteria
    -- (TuneIn listed none). Each kind gets Tidal's own number for it: 3 for
    -- tracks, 6 for playlists. Nothing is asked on the way. A found song is
    -- played out of its album container (LIBALBUM-<album_id> on Tidal): the
    -- SEARCHED_TRACKS- container the spec describes the MODEL 60n rejects.
    it "searches the source that can, and returns playable tracks" $ do
      results <- fixture "search_ok_computer.json"
      (found, cmds) <- withLive (scripted [("browse/search", results)]) (doing (search TrackKind "Ok Computer"))
      sent cmds `shouldBe` [("browse/search", "sid=10&search=Ok Computer&scid=3")]
      length found `shouldBe` 50
      map (.target) found
        `shouldSatisfy` all (\case PlayTrack (SourceId 10) (ContainerId cid) _ -> "LIBALBUM-" `T.isPrefixOf` cid; _ -> False)

    it "each kind goes out with the source's own number for it" $ do
      results <- fixture "search_ok_computer.json"
      (_, cmds) <- withLive (scripted [("browse/search", results)]) (doing (search PlaylistKind "chill"))
      map snd (sent cmds) `shouldBe` ["sid=10&search=chill&scid=6"]

    -- The device says once more that none of its sources can be searched.
    it "throws NowhereToSearch when no source can search, and does not search" $ do
      replies <- catalogueReplies "{\"heos\": {\"command\": \"browse/get_search_criteria\", \"result\": \"success\", \"message\": \"\"}, \"payload\": []}\r\n"
      (_, cmds) <- withLive (scripted replies) $ \d ->
        (withCatalogue (\c -> c{criteria = Map.empty}) d >>= doing (search TrackKind "x")) `shouldThrow` (== NowhereToSearch)
      map fst (sent cmds) `shouldNotContain` ["browse/search"]

    -- What broke live: the link came back while the device's online
    -- services were still starting, the catalogue had the five local
    -- sources only, and the search kept saying "nothing can search" after
    -- Tidal was back. Now the device is asked again, once.
    it "asks the device again when no source can search" $ do
      results <- fixture "search_ok_computer.json"
      replies <- fixture "search_criteria.json" >>= catalogueReplies
      let offline c = c{sources = [s | s <- c.sources, s.sid /= SourceId 10]}
      (found, cmds) <- withLive (scripted (("browse/search", results) : replies)) $ \d -> do
        _ <- withCatalogue offline d >>= doing (search TrackKind "x")
        doing (search TrackKind "x") d
      length found `shouldBe` 50
      length (filter ((== "browse/get_music_sources") . fst) (sent cmds)) `shouldBe` 1

    -- The user signs out of Tidal and in to Qobuz. The catalogue changes
    -- while the device lives, so it is read on every call.
    it "follows a catalogue changed after start-up" $ do
      results <- fixture "search_ok_computer.json"
      let moved s
            | s.sid == SourceId 10 = s{serviceUsername = Nothing}
            | s.sid == SourceId 30 = s{available = True, serviceUsername = Just "listener@example.com"}
            | otherwise = s
          toQobuz c = c{sources = map moved c.sources, criteria = Map.mapKeys (\k -> if k == SourceId 10 then SourceId 30 else k) c.criteria}
      (_, cmds) <- withLive (scripted [("browse/search", results)]) $ \d -> do
        _ <- doing (search TrackKind "x") d
        withCatalogue toQobuz d >>= doing (search TrackKind "x")
      map snd (sent cmds) `shouldBe` ["sid=10&search=x&scid=3", "sid=30&search=x&scid=3"]

  describe "radio" $ do
    let groove = MediaId "s138946"
        onStream act sendEvent line = when (commandPath line == "browse/play_stream") (act sendEvent)
        startsPlaying sendEvent = sendEvent (eventLine "player_state_changed" "pid=1&state=play")

    -- In the recorded catalogue TuneIn is neither available nor signed in,
    -- and lists no criteria: 'search' would pass it by. Radio needs none
    -- of that.
    it "searchStations asks TuneIn, though it is not marked available" $ do
      results <- fixture "search_station.json"
      (stations, cmds) <- withLive (scripted [("browse/search", results)]) (doing (searchStations "jazz"))
      sent cmds `shouldBe` [("browse/search", "sid=3&search=jazz&scid=4")]
      length stations `shouldBe` 10
      map (.name) (take 2 stations) `shouldBe` ["One Jazz", "Rádio Bossa Jazz Brasil"]

    it "searchStations is empty when nothing is found" $ do
      (stations, _) <- withLive (scripted [("browse/search", emptySearch)]) (doing (searchStations "zzz"))
      stations `shouldBe` []

    -- Tried live: the id is enough, the device finds the name by itself.
    it "playStation sends the station's id and nothing else about it" $ do
      reply <- ourFixture "play_station.json"
      (started, cmds) <- withFakeDeviceAfter (onStream startsPlaying) Nothing (scripted [("browse/play_stream", reply)]) (doing (playStation groove))
      started `shouldBe` True
      sent cmds `shouldBe` [("browse/play_stream", "pid=1&sid=3&mid=s138946")]

    it "playStation answers when the device says it plays, not before" $ do
      let later sendEvent = void . forkIO $ threadDelay 200000 >> startsPlaying sendEvent
      began <- getMonotonicTime
      (started, _) <- withFakeDeviceAfter (onStream later) Nothing replyTo (doing (playStation groove))
      ended <- getMonotonicTime
      started `shouldBe` True
      (ended - began) `shouldSatisfy` (>= 0.19)

    it "a refused station throws the device's error" $ do
      let refused = scripted [("browse/play_stream", failReply "browse/play_stream" "eid=14&text=cannot play")]
      withLive refused (doing (playStation groove))
        `shouldThrow` (== Refused (Just 14) (Just "cannot play"))

  -- No telnet line: a power command fails with its own error, not with
  -- AvrNoReply, which would say the amplifier was asked and kept quiet.
  -- The HEOS side works on regardless.
  describe "power without a telnet line" $ do
    it "refuses to read the power" $
      withLive replyTo (doing getPower) `shouldThrow` (== AvrDisabled)

    it "refuses to switch the power" $ do
      withLive replyTo (doing turnOn) `shouldThrow` (== AvrDisabled)
      withLive replyTo (doing turnOff) `shouldThrow` (== AvrDisabled)

    it "still plays" $ do
      (_, cmds) <- withLive replyTo (doing play)
      map fst (sent cmds) `shouldBe` ["player/set_play_state"]
