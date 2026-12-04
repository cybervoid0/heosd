-- | The operations over a fake device: each action must turn into the
--   right command on the wire, each query must be answered from the
--   catalogue or the cache without a command, and each reply must become
--   the right value. Nothing here is about sockets; that is
--   ConnectionSpec's job. The telnet side is AvrSpec's.
module Heos.OperationsSpec (spec) where

import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Map qualified as Map
import Data.Text qualified as T
import Heos.Device (Catalogue (..), Device)
import Heos.Error (AvrError (..), CommandError (..))
import Heos.FakeDevice (commandPath, commandQuery, failReply, fixture, replyTo, scripted, withCatalogue, withFakeDevice)
import Heos.Operations
import Heos.Types
import Test.Hspec

-- Run the operations over a device whose HEOS side answers with `reply`.
-- No telnet line: the HEOS operations never touch it.
withLive :: (ByteString -> ByteString) -> (Device -> IO a) -> IO (a, [ByteString])
withLive = withFakeDevice Nothing

-- The commands the device saw, as (path, query without SEQUENCE).
sent :: [ByteString] -> [(ByteString, ByteString)]
sent = map (\l -> (commandPath l, dropSeq (commandQuery l)))
 where
  dropSeq q = BS.intercalate "&" [p | p <- BC.split '&' q, not ("SEQUENCE=" `BS.isPrefixOf` p)]

-- A search that went through and found nothing: success, an empty payload.
emptySearch :: ByteString
emptySearch =
  "{\"heos\": {\"command\": \"browse/search\", \"result\": \"success\", \"message\": \"sid=10&search=zzz&scid=3&returned=0&count=0\"}, \"payload\": []}\r\n"

isUnreadable :: CommandError -> Bool
isUnreadable = \case Unreadable _ -> True; _ -> False

spec :: Spec
spec = describe "Heos.Operations" $ do
  describe "commands going out" $ do
    it "setVolume becomes player/set_volume for the configured player" $ do
      (_, cmds) <- withLive replyTo (`setVolume` 7)
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=7")]

    it "volumeUp and volumeDown carry the step" $ do
      (_, cmds) <- withLive replyTo (\d -> volumeUp d 2 >> volumeDown d 3)
      sent cmds `shouldBe` [("player/volume_up", "pid=1&step=2"), ("player/volume_down", "pid=1&step=3")]

    it "play, pause and stop render the state" $ do
      (_, cmds) <- withLive replyTo (\d -> play d >> pause d >> stop d)
      sent cmds `shouldBe` [("player/set_play_state", "pid=1&state=play"), ("player/set_play_state", "pid=1&state=pause"), ("player/set_play_state", "pid=1&state=stop")]

    -- Mute is a switch of its own on the device, not volume 0: the level
    -- survives it, and the device toggles it in one command.
    it "mute becomes player/toggle_mute, and does not set the volume" $ do
      (_, cmds) <- withLive replyTo mute
      sent cmds `shouldBe` [("player/toggle_mute", "pid=1")]

    it "clearQueue becomes player/clear_queue for the configured player" $ do
      (_, cmds) <- withLive replyTo clearQueue
      sent cmds `shouldBe` [("player/clear_queue", "pid=1")]

    -- Easy to swap, and nothing but a test would notice.
    it "playNext and playPrevious are not mixed up" $ do
      (_, cmds) <- withLive replyTo (\d -> next d >> prev d)
      map fst (sent cmds) `shouldBe` ["player/play_next", "player/play_previous"]

    it "enqueue of a track sends sid, cid, mid and the mode" $ do
      (_, cmds) <- withLive replyTo (\d -> enqueue d AddToEnd (PlayTrack (SourceId 10) (ContainerId "SEARCHED_TRACKS-x") (MediaId "5")))
      sent cmds `shouldBe` [("browse/add_to_queue", "pid=1&sid=10&cid=SEARCHED_TRACKS-x&mid=5&aid=3")]

    it "enqueue of a container sends sid and cid, no mid" $ do
      (_, cmds) <- withLive replyTo (\d -> enqueue d AddPlayNow (PlayContainer (SourceId 10) (ContainerId "77")))
      sent cmds `shouldBe` [("browse/add_to_queue", "pid=1&sid=10&cid=77&aid=1")]

    -- What the device answered on a bare album_id as cid: the refusal must
    -- reach the caller as the device's own eid and text, not as a quiet ().
    it "a refused playItem throws the device's error" $ do
      let refused = scripted [("browse/add_to_queue", failReply "browse/add_to_queue" "eid=14&text=cannot play")]
      withLive refused (`playItem` PlayContainer (SourceId 10) (ContainerId "443242286"))
        `shouldThrow` (== Refused (Just 14) (Just "cannot play"))

    -- The first replaces the queue and starts, the rest line up behind it.
    it "playAll replaces the queue with the first item and appends the rest" $ do
      let item n = PlayContainer (SourceId 10) (ContainerId n)
      (_, cmds) <- withLive replyTo (`playAll` [item "a", item "b", item "c"])
      map snd (sent cmds) `shouldBe` ["pid=1&sid=10&cid=a&aid=4", "pid=1&sid=10&cid=b&aid=3", "pid=1&sid=10&cid=c&aid=3"]

  -- The queue is not cached: each look asks the device, and the whole
  -- queue comes back (no range), decoded from what the device sends.
  describe "queue" $ do
    it "showQueue asks the device for the whole queue and decodes it" $ do
      queue <- fixture "get_queue.json"
      (items, cmds) <- withLive (scripted [("player/get_queue", queue)]) showQueue
      sent cmds `shouldBe` [("player/get_queue", "pid=1")]
      length items `shouldBe` 75
      map (.song) (take 2 items) `shouldBe` ["Heaven's Gonna Burn Your Eyes", "Facing East"]
      map (.qid) (take 2 items) `shouldBe` [QueueId 1, QueueId 2]

    it "a queue reply without payload is Unreadable" $
      withLive replyTo showQueue `shouldThrow` isUnreadable

  -- Stage 30's check: "what plays" is answered at once, from the cache the
  -- tracker keeps, and the device is not asked.
  describe "queries answered from the cache" $ do
    it "getVolume comes from the cache, no command sent" $ do
      (v, cmds) <- withLive replyTo getVolume
      v `shouldBe` 15
      cmds `shouldBe` []

    it "getMute comes from the cache, no command sent" $ do
      (m, cmds) <- withLive replyTo getMute
      m `shouldBe` Off
      cmds `shouldBe` []

    it "getPlayState comes from the cache, no command sent" $ do
      (s, cmds) <- withLive replyTo getPlayState
      s `shouldBe` Play
      cmds `shouldBe` []

    it "getNowPlaying comes from the cache, no command sent" $ do
      (t, cmds) <- withLive replyTo getNowPlaying
      t `shouldBe` Nothing
      cmds `shouldBe` []

    it "getPlayers and getSources come from the catalogue, no command sent" $ do
      ((ps, ss), cmds) <- withLive replyTo (\d -> (,) <$> getPlayers d <*> getSources d)
      map (.name) ps `shouldBe` ["Marantz MODEL 60n"]
      length ss `shouldBe` 11
      cmds `shouldBe` []

  describe "replies coming back" $ do
    -- A reply the handler cannot make sense of is Unreadable, not a
    -- silent default: here the device answered the search without results.
    it "a reply without payload where one is expected is Unreadable" $
      withLive replyTo (\d -> search d (SourceId 10) TrackKind "x") `shouldThrow` isUnreadable

  describe "search" $ do
    -- Which sources can take the search is known since start-up too: from
    -- the recorded catalogue only Tidal is available, signed in and lists
    -- the criteria; TuneIn listed none.
    it "getSearchable answers from the catalogue, without asking the device" $ do
      (sids, cmds) <- withLive replyTo (\d -> (,) <$> getSearchable d TrackKind <*> getSearchable d PlaylistKind)
      sids `shouldBe` ([SourceId 10], [SourceId 10])
      cmds `shouldBe` []

    -- What broke live: the link came back while the device's online
    -- services were still starting, the catalogue had the five local
    -- sources only, and the search kept saying "nothing can search" after
    -- Tidal was back. The catalogue changes while the device lives, so the
    -- answer is read from it on every call, not from start-up.
    it "getSearchable follows a catalogue changed after start-up" $ do
      let offline c = c{sources = [s | s <- c.sources, s.sid /= SourceId 10]}
      (sids, _) <- withLive replyTo $ \d -> do
        full <- getSources d
        without <- withCatalogue offline d >>= (`getSearchable` TrackKind)
        with <- withCatalogue (\c -> c{sources = full}) d >>= (`getSearchable` TrackKind)
        pure (without, with)
      sids `shouldBe` ([], [SourceId 10])

    -- The criteria are in the catalogue since start-up: the search goes
    -- straight to the device with the matching scid. A found song is played
    -- out of its album container (LIBALBUM-<album_id> on Tidal): the
    -- SEARCHED_TRACKS- container the spec describes the MODEL 60n rejects.
    it "searches with the scid from the catalogue and returns playable tracks" $ do
      results <- fixture "search_ok_computer.json"
      (found, cmds) <-
        withLive
          (scripted [("browse/search", results)])
          (\d -> search d (SourceId 10) TrackKind "Ok Computer")
      sent cmds `shouldBe` [("browse/search", "sid=10&search=Ok Computer&scid=3")]
      length found `shouldBe` 50
      map (.target) found
        `shouldSatisfy` all (\case PlayTrack (SourceId 10) (ContainerId cid) _ -> "LIBALBUM-" `T.isPrefixOf` cid; _ -> False)

    it "picks the scid the device gave for the kind, not a fixed number" $ do
      results <- fixture "search_ok_computer.json"
      (_, cmds) <-
        withLive
          (scripted [("browse/search", results)])
          (\d -> search d (SourceId 10) PlaylistKind "chill")
      map snd (sent cmds) `shouldBe` ["sid=10&search=chill&scid=6"]

    it "fails with Unreadable, without searching, when the source has no such criterion" $ do
      withLive replyTo (\d -> search d (SourceId 3) TrackKind "x") `shouldThrow` isUnreadable

    it "fails with Unreadable, without searching, for a source the device does not list" $ do
      withLive replyTo (\d -> search d (SourceId 99) TrackKind "x") `shouldThrow` isUnreadable

  -- Search without naming the source: the caller says what to look for,
  -- the operations pick the source themselves. What the remote and the MCP
  -- tools stand on.
  describe "find" $ do
    it "findSource picks the source from the catalogue, without asking the device" $ do
      (sid, cmds) <- withLive replyTo (`findSource` TrackKind)
      sid `shouldBe` SourceId 10
      cmds `shouldBe` []

    it "findSource fails with Unreadable when no source can search" $ do
      let noCriteria = withCatalogue (\c -> c{criteria = Map.empty})
      withLive replyTo (noCriteria >=> (`findSource` TrackKind)) `shouldThrow` isUnreadable

    it "findMany searches the source findSource picks, with its scid" $ do
      results <- fixture "search_ok_computer.json"
      (found, cmds) <- withLive (scripted [("browse/search", results)]) (\d -> findMany d TrackKind "Ok Computer")
      sent cmds `shouldBe` [("browse/search", "sid=10&search=Ok Computer&scid=3")]
      length found `shouldBe` 50

    it "findOne takes the first result, with one search" $ do
      results <- fixture "search_ok_computer.json"
      (found, cmds) <- withLive (scripted [("browse/search", results)]) (\d -> findOne d TrackKind "Ok Computer")
      (found.name, found.artist) `shouldBe` ("ok computer", Just "Sef")
      map fst (sent cmds) `shouldBe` ["browse/search"]

    -- The device answered, there is simply nothing. Unreadable for now; the
    -- MCP tools will want to say "nothing found" in words of their own.
    it "findOne fails with Unreadable when the search finds nothing" $ do
      let nothing = scripted [("browse/search", emptySearch)]
      withLive nothing (\d -> findOne d TrackKind "zzz") `shouldThrow` isUnreadable

  -- No telnet line: a power command fails with its own error, not with
  -- AvrNoReply, which would say the amplifier was asked and kept quiet.
  -- The HEOS side works on regardless.
  describe "power without a telnet line" $ do
    it "refuses to read the power" $
      withLive replyTo getPower `shouldThrow` (== AvrUnavailable)

    it "refuses to switch the power" $ do
      withLive replyTo turnOn `shouldThrow` (== AvrUnavailable)
      withLive replyTo turnOff `shouldThrow` (== AvrUnavailable)

    it "still plays" $ do
      (_, cmds) <- withLive replyTo play
      map fst (sent cmds) `shouldBe` ["player/set_play_state"]
