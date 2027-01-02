{-# LANGUAGE TemplateHaskell #-}

-- | The MCP tools over a fake device. Two layers: what the agent sees and
--   sends (the derived schema and argument decoding, the same derive line
--   the server uses), and what each call does on the wire and says back.
module Heosd.McpSpec (spec) where

import Control.Concurrent (MVar, newMVar, readMVar, threadDelay)
import Control.Concurrent.Async (Async, async, cancel, poll, wait)
import Control.Concurrent.STM (readTVarIO)
import Control.Exception (throwIO)
import Control.Monad (forM_, when, (>=>))
import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (isPrefixOf)
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, addUTCTime, getCurrentTime)
import Heos.Error (ConnectionError (..))
import Heos.FakeAmp (replyingWith, statefulAmp, withAmp)
import Heos.FakeDevice (bounded, catalogueReplies, commandPath, complaints, emptySearch, eventLine, failReply, fixture, messageReply, ourFixture, playersLine, replyTo, scripted, sent, withCatalogue, withFakeDevice, withFakeDeviceAfter, withLive, withLiveState)
import Heos.Internal (Catalogue (..), DeviceEnv (..), DeviceState (..))
import Heos.Internal qualified as D (LiveState (..))
import Heos.Logger (Severity (..), capturing)
import Heos.Types (ContainerId (..), MediaId (..), OnOff (..), Playable (..), PlayerId (..), QueueId (..), SourceId (..))
import Heos.Types qualified as H (PlayState (..), RepeatMode (..), Track (..))
import Heosd.Mcp
import Heosd.Service (DefaultService (..))
import MCP.Server (Content (..), ToolCallHandler, ToolDefinition (..), ToolListHandler, ToolResult (..), anonymousContext)
import MCP.Server.Derive (deriveToolHandlerWithDescription)
import Test.Hspec
import Test.QuickCheck (Gen, choose, elements, forAll, listOf1, oneof, (===))

-- The tools exactly as the server derives them, over the given device.
toolsFor :: MVar (Maybe HeosdTimer) -> IO DeviceEnv -> (ToolListHandler, ToolCallHandler)
toolsFor timer getDevice = $(deriveToolHandlerWithDescription ''HeosTool 'handle descriptions)
 where
  handle = handleTool mempty limits onTidal getDevice timer

-- What the tools are held to in these tests: no louder than 40, no more
-- than 10 search results.
limits :: HeosToolSettings
limits = HeosToolSettings{maxVolume = 40, searchResAmount = 10, timerEndsWithClient = False}

-- The user has chosen Tidal. The choosing itself is ServiceSpec's.
onTidal :: DefaultService
onTidal = DefaultService{recall = pure (Just "Tidal"), remember = \_ -> pure True}

-- The tool definitions as the agent gets them in tools/list.
listed :: IO [ToolDefinition]
listed = do
  timer <- noTimer
  fst (toolsFor timer (fail "tools/list must not touch the device")) anonymousContext

-- A call the way the agent makes it: a tool name and JSON arguments.
callJson :: DeviceEnv -> Text -> [(Text, Value)] -> IO (Either String ToolResult)
callJson dev name args = do
  timer <- noTimer
  either (Left . show) Right <$> snd (toolsFor timer (pure dev)) anonymousContext name (Map.fromList args)

-- A call with the arguments already decoded.
call :: HeosTool -> DeviceEnv -> IO ToolResult
call = callWith limits

-- The same call under other limits.
callWith :: HeosToolSettings -> HeosTool -> DeviceEnv -> IO ToolResult
callWith held tool dev = do
  timer <- noTimer
  handleTool mempty held onTidal (pure dev) timer anonymousContext tool

-- No sleep timer set, as when the daemon starts.
noTimer :: IO (MVar (Maybe HeosdTimer))
noTimer = newMVar Nothing

-- A call that shares its sleep timer with other calls, as they do in the
-- daemon.
callSharing :: MVar (Maybe HeosdTimer) -> HeosTool -> DeviceEnv -> IO ToolResult
callSharing timer tool dev = handleTool mempty limits onTidal (pure dev) timer anonymousContext tool

-- A timer whose thread is this one, due in so many seconds from now.
timerDue :: Int -> Async () -> IO (MVar (Maybe HeosdTimer))
timerDue seconds thread = do
  now <- getCurrentTime
  newMVar (Just HeosdTimer{thread, endsAt = addUTCTime (fromIntegral seconds) now})

-- The timer of this player goes off, so many seconds late: what its thread
-- does then, up to its end.
goesOff :: NominalDiffTime -> PlayerId -> DeviceEnv -> IO ()
goesOff late player d = do
  due <- addUTCTime (-late) <$> getCurrentTime
  bounded $ stopMusicAt mempty (pure d) player due

-- A timer thread that is still waiting: far longer than a test runs.
waiting :: IO (Async ())
waiting = async (threadDelay 600_000_000)

-- heos_power as the agent calls it: askPower "on" is {"power": "on"}. A call
-- the server could not read fails the test.
askPower :: Text -> DeviceEnv -> IO ToolResult
askPower value d = callJson d "heos_power" [("power", String value)] >>= either fail pure

-- The device with no music on.
idle :: DeviceEnv -> IO DeviceEnv
idle = withLiveState (\l -> l{D.playState = H.Stop})

-- What the device was told to do, without the questions it was asked.
changes :: [ByteString] -> [(ByteString, ByteString)]
changes = filter (not . ("player/get_" `BS.isPrefixOf`) . fst) . sent

-- The device as the tracker leaves it after mute=on came in.
mutedDevice :: DeviceEnv -> IO DeviceEnv
mutedDevice = withLiveState (\l -> l{D.muted = On})

-- The device as the tracker leaves it after these repeat and shuffle.
inMode :: H.RepeatMode -> OnOff -> DeviceEnv -> IO DeviceEnv
inMode repeatMode shuffle = withLiveState (\l -> l{D.repeatMode = repeatMode, D.shuffle = shuffle})

-- What the tool said back, all text blocks together.
said :: ToolResult -> Text
said r = T.concat [t | ContentText t <- r.toolResultContent]

-- Something playable with addresses like the ones the services give, and
-- worse: with spaces and colons, but never empty.
genPlayable :: Gen Playable
genPlayable = oneof [PlayContainer <$> source <*> (ContainerId <$> part), PlayArtist <$> source <*> (ContainerId <$> part), PlayTrack <$> source <*> (MediaId <$> part)]
 where
  source = SourceId <$> choose (1, 30000)
  part = T.pack <$> listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_: "))

-- Ids as heos_search prints them: two albums and a track of the second.
kidA, okComputer, karmaPolice :: Text
kidA = "10:container:LIBALBUM-67890"
okComputer = "10:container:LIBALBUM-58990510"
karmaPolice = "10:track:58990516"

-- A HEOS side that answers the search with these results.
searchReplying :: ByteString -> ByteString -> ByteString
searchReplying results = scripted [("browse/search", results)]

-- The recorded queue of 75 tracks: three Thievery Corporation albums
-- first, Nightmares on Wax last.
queued :: IO (ByteString -> ByteString)
queued = (\q -> scripted [("player/get_queue", q)]) <$> ourFixture "get_queue.json"

-- The device as the tracker leaves it while the queue's track n plays.
playingTrack :: Int -> DeviceEnv -> IO DeviceEnv
playingTrack n = withLiveState (\l -> l{D.nowPlaying = Just track})
 where
  track = H.Track{trackType = "song", song = "", station = Nothing, album = "", artist = "", imageUrl = "", albumId = Nothing, mid = MediaId "", qid = QueueId n, sid = SourceId 10}

-- What was put into the queue, without the questions asked around it.
added :: [ByteString] -> [(ByteString, ByteString)]
added = filter ((== "browse/add_to_queue") . fst) . sent

searching :: IO (ByteString -> ByteString)
searching = (\results -> scripted [("browse/search", results)]) <$> fixture "search_ok_computer.json"

-- A device with these playlists saved: name and id.
saved :: [(ByteString, ByteString)] -> ByteString -> ByteString
saved playlists = scripted [("browse/browse", "{\"heos\": {\"command\": \"browse/browse\", \"result\": \"success\", \"message\": \"sid=1025\"}, \"payload\": [" <> BS.intercalate ", " (map entry playlists) <> "]}\r\n")]
 where
  entry (name, cid) = "{\"container\": \"yes\", \"type\": \"playlist\", \"cid\": \"" <> cid <> "\", \"playable\": \"yes\", \"name\": \"" <> name <> "\", \"image_url\": \"\"}"

-- The same device with music in its queue.
savedAndQueued :: [(ByteString, ByteString)] -> IO (ByteString -> ByteString)
savedAndQueued playlists = do
  queue <- ourFixture "get_queue.json"
  pure $ \line -> if commandPath line == "player/get_queue" then queue else saved playlists line

-- A device with many playlists, as (id, name). It gives a hundred at a time,
-- from the place the range names, and says how many there are.
shelf :: [(Int, ByteString)] -> ByteString -> ByteString
shelf playlists line
  | commandPath line /= "browse/browse" = replyTo line
  | null part = failReply "browse/browse" "eid=9&text=Out of range"
  | otherwise = "{\"heos\": {\"command\": \"browse/browse\", \"result\": \"success\", \"message\": \"sid=1025&returned=" <> num (length part) <> "&count=" <> num (length playlists) <> "\"}, \"payload\": [" <> BS.intercalate ", " (map entry part) <> "]}\r\n"
 where
  part = take 100 (drop (numberAfter "range=" line) playlists)
  entry (n, name) = "{\"container\": \"yes\", \"type\": \"playlist\", \"cid\": \"" <> num n <> "\", \"playable\": \"yes\", \"name\": \"" <> name <> "\", \"image_url\": \"\"}"
  num = BC.pack . show

-- 101 playlists: these have the name given, the others "List".
someNamed :: ByteString -> [Int] -> [(Int, ByteString)]
someNamed name places = [(n, if n `elem` places then name else "List") | n <- [1 .. 101]]

-- numberAfter "range=" "heos://browse/browse?sid=1025&range=99,198" -> 99
numberAfter :: ByteString -> ByteString -> Int
numberAfter key = maybe 0 fst . BC.readInt . BS.drop (BS.length key) . snd . BS.breakSubstring key

-- The device that did not tell at the start how to search it.
unsearchable :: DeviceEnv -> IO DeviceEnv
unsearchable = withCatalogue (\c -> c{criteria = Map.empty})

-- The input schema of one tool, as JSON.
schemaOf :: Text -> [ToolDefinition] -> Value
schemaOf name defs = case [toJSON d.toolDefinitionInputSchema | d <- defs, d.toolDefinitionName == name] of
  [s] -> s
  _ -> error ("no tool " <> T.unpack name)

-- One property of a schema.
property :: Text -> Value -> Maybe Value
property name (Object o) = case KM.lookup "properties" o of
  Just (Object ps) -> KM.lookup (Key.fromText name) ps
  _ -> Nothing
property _ _ = Nothing

field :: Text -> Value -> Maybe Value
field name (Object o) = KM.lookup (Key.fromText name) o
field _ _ = Nothing

spec :: Spec
spec = describe "Heosd.Mcp" $ do
  describe "what the agent sees" $ do
    it "fourteen tools, named in snake_case" $ do
      defs <- listed
      map (.toolDefinitionName) defs
        `shouldMatchList` ["heos_status", "heos_queue", "heos_play_music", "heos_play_found", "heos_search", "heos_services", "heos_transport", "heos_volume", "heos_power", "heos_sleep", "heos_play_mode", "heos_playlists", "heos_search_radio", "heos_play_radio"]

    -- A tool without a description is a guess for the agent: the derive
    -- falls back to the constructor's name.
    it "every tool has a description of its own" $ do
      defs <- listed
      [d.toolDefinitionName | d <- defs, T.length d.toolDefinitionDescription < 20] `shouldBe` []

    -- An argument missing from 'descriptions' is not left bare: the
    -- library puts the argument's own name there ("numbers" for numbers),
    -- which tells the agent nothing.
    it "every argument has a description" $ do
      defs <- listed
      let undescribed =
            [ (d.toolDefinitionName, arg)
            | d <- defs
            , Just (Object ps) <- [field "properties" (toJSON d.toolDefinitionInputSchema)]
            , (arg, p) <- KM.toList ps
            , field "description" p `elem` [Nothing, Just (toJSON (Key.toText arg))]
            ]
      undescribed `shouldBe` []

    it "the choices are plain words, not the protocol's names" $ do
      defs <- listed
      (property "action" (schemaOf "heos_transport" defs) >>= field "enum")
        `shouldBe` Just (toJSON ["play", "pause", "next", "previous" :: Text])
      (property "mode" (schemaOf "heos_play_music" defs) >>= field "enum")
        `shouldBe` Just (toJSON ["replace", "play_next", "append" :: Text])
      (property "kind" (schemaOf "heos_search" defs) >>= field "enum")
        `shouldBe` Just (toJSON ["artist", "album", "track", "playlist" :: Text])
      (property "repeat" (schemaOf "heos_play_mode" defs) >>= field "enum")
        `shouldBe` Just (toJSON ["all", "one", "no_repeat" :: Text])
      (property "shuffle" (schemaOf "heos_play_mode" defs) >>= field "enum")
        `shouldBe` Just (toJSON ["on", "off" :: Text])
      (property "edit" (schemaOf "heos_playlists" defs) >>= field "enum")
        `shouldBe` Just (toJSON ["save", "delete" :: Text])

    it "only the query is required" $ do
      defs <- listed
      field "required" (schemaOf "heos_play_music" defs) `shouldBe` Just (toJSON ["query" :: Text])
      field "required" (schemaOf "heos_volume" defs) `shouldNotBe` Just (toJSON ["level" :: Text])

    it "playing the found asks for the ids only, and takes the same modes" $ do
      defs <- listed
      field "required" (schemaOf "heos_play_found" defs) `shouldBe` Just (toJSON ["ids" :: Text])
      (property "mode" (schemaOf "heos_play_found" defs) >>= field "enum")
        `shouldBe` Just (toJSON ["replace", "play_next", "append" :: Text])

  describe "arguments as the agent sends them" $ do
    it "a transport call by its JSON name reaches the device" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_transport" [("action", "pause")])
      fmap said result `shouldBe` Right "Paused."
      sent cmds `shouldBe` [("player/set_play_state", "pid=1&state=pause")]

    it "an action outside the list is turned away before the device hears of it" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_transport" [("action", "stop")])
      result `shouldSatisfy` either (const True) (const False)
      cmds `shouldBe` []

    it "the optional arguments may be left out" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_volume" [])
      fmap said result `shouldBe` Right "Volume 15."
      cmds `shouldBe` []

    it "a mode by its JSON name" $ do
      reply <- searching
      (_, cmds) <- withLive reply (\d -> callJson d "heos_play_music" [("query", "Ok Computer"), ("mode", "append")])
      map fst (sent cmds) `shouldBe` ["browse/search", "browse/add_to_queue"]
      map snd (sent cmds) `shouldSatisfy` any ("aid=3" `BS.isSuffixOf`)

    it "a list of ids as a JSON array" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_play_found" [("ids", toJSON [kidA, karmaPolice]), ("mode", "append")])
      fmap said result `shouldBe` Right "Added to the end of the queue: 2 item(s)."
      map fst (sent cmds) `shouldBe` ["browse/add_to_queue", "browse/add_to_queue"]

  describe "heos_status" $ do
    it "answers from the cache, asking the device nothing" $ do
      (result, cmds) <- withLive replyTo (idle >=> call HeosStatus)
      said result `shouldBe` "Nothing is playing. Volume 15. Repeat off. Shuffle off."
      cmds `shouldBe` []

    -- Found in the live test: muted, the status said nothing of it, and an
    -- agent asked "why is it quiet" would turn the volume up.
    it "says when the sound is muted" $ do
      (result, _) <- withLive replyTo (idle >=> mutedDevice >=> call HeosStatus)
      said result `shouldBe` "Nothing is playing. Muted. Volume 15. Repeat off. Shuffle off."

    forM_
      [ (H.RepeatOff, On, "Repeat off. Shuffle on.")
      , (H.RepeatAll, Off, "Repeating the queue. Shuffle off.")
      , (H.RepeatOne, On, "Repeating this track. Shuffle on.")
      ]
      $ \(repeatMode, shuffle, note) ->
        it ("says \"" <> T.unpack note <> "\"") $ do
          (result, _) <- withLive replyTo (idle >=> inMode repeatMode shuffle >=> call HeosStatus)
          said result `shouldBe` "Nothing is playing. Volume 15. " <> note

    it "says that music plays even when the track cannot be read" $ do
      (result, _) <- withLive replyTo (call HeosStatus)
      said result `shouldBe` "Playing, but the device does not tell what. Volume 15. Repeat off. Shuffle off."

    -- On the radio the song is only half the answer: the station is what the
    -- user chose.
    it "names the station when the radio plays" $ do
      let onAir t = t{H.song = "Alone Together", H.artist = "Bobby Timmons", H.station = Just "The Jazz Groove"}
          radio = withLiveState (\l -> l{D.nowPlaying = onAir <$> l.nowPlaying})
      (result, _) <- withLive replyTo (playingTrack 1 >=> radio >=> call HeosStatus)
      said result `shouldBe` "Playing: Alone Together by Bobby Timmons, on The Jazz Groove. Volume 15. Repeat off. Shuffle off."

    -- Found in a live test: right after a station starts, the device gives
    -- the song but an empty station name, and the status said "on .".
    it "leaves the station out while its name is still empty" $ do
      let onAir t = t{H.song = "Winds of the Gods", H.artist = "Billy Denk", H.station = Just ""}
          radio = withLiveState (\l -> l{D.nowPlaying = onAir <$> l.nowPlaying})
      (result, _) <- withLive replyTo (playingTrack 1 >=> radio >=> call HeosStatus)
      said result `shouldBe` "Playing: Winds of the Gods by Billy Denk. Volume 15. Repeat off. Shuffle off."

    it "says nothing of a station when a plain track plays" $ do
      let named = withLiveState (\l -> l{D.nowPlaying = (\t -> t{H.song = "Mir", H.artist = "OTT", H.album = "Skylon"}) <$> l.nowPlaying})
      (result, _) <- withLive replyTo (playingTrack 1 >=> named >=> call HeosStatus)
      said result `shouldSatisfy` ("Playing: Mir by OTT, from Skylon. Volume" `T.isPrefixOf`)

  -- Asked for by the agent in the live test: after "added to the queue"
  -- it had no way to see the queue. The queue is not cached: each call
  -- asks the device.
  describe "heos_queue" $ do
    it "says which track plays, then the next ten, and how many more" $ do
      reply <- queued
      (result, cmds) <- withLive reply (playingTrack 2 >=> call (HeosQueue Nothing Nothing))
      let lines' = T.lines (said result)
      take 2 lines'
        `shouldBe` [ "Track 2 of 75 is playing: Facing East by Thievery Corporation, from The Richest Man In Babylon."
                   , "3. The Outernationalist by Thievery Corporation, from The Richest Man In Babylon"
                   ]
      map (T.takeWhile (/= '.')) (drop 1 lines') `shouldBe` map (T.pack . show) [3 .. 12 :: Int] <> ["And 63 more"]
      sent cmds `shouldBe` [("player/get_queue", "pid=1")]

    -- Found in a live test: the device was in standby, and the queue still
    -- said its first track "is playing".
    forM_ [(H.Pause, "is paused"), (H.Stop, "is stopped")] $ \(state, words') ->
      it ("says the track " <> T.unpack words' <> " when it does not play") $ do
        reply <- queued
        (result, _) <- withLive reply (playingTrack 2 >=> withLiveState (\l -> l{D.playState = state}) >=> call (HeosQueue Nothing Nothing))
        take 1 (T.lines (said result))
          `shouldBe` ["Track 2 of 75 " <> words' <> ": Facing East by Thievery Corporation, from The Richest Man In Babylon."]

    it "near the end, lists what is left and no more" $ do
      reply <- queued
      (result, _) <- withLive reply (playingTrack 74 >=> call (HeosQueue Nothing Nothing))
      T.lines (said result)
        `shouldBe` [ "Track 74 of 75 is playing: Rise (Reprise) by Nightmares on Wax, from Smokers Delight."
                   , "75. Gambia Via Vagator Beach by Nightmares on Wax, from Smokers Delight"
                   ]

    -- Nothing plays, or something outside the queue does (a radio
    -- station): the queue is listed from its start.
    it "with nothing from the queue playing, lists it from the start" $ do
      reply <- queued
      (result, _) <- withLive reply (idle >=> call (HeosQueue Nothing Nothing))
      let lines' = T.lines (said result)
      take 2 lines'
        `shouldBe` [ "75 tracks in the queue, none of them playing."
                   , "1. Heaven's Gonna Burn Your Eyes by Thievery Corporation, from The Richest Man In Babylon"
                   ]
      last lines' `shouldBe` "And 65 more."

    -- Found in a live test: a station reports qid 1, and the queue said
    -- its first track "is playing" while the radio was on.
    it "does not take a radio station for the first track of the queue" $ do
      reply <- queued
      let onAir t = t{H.trackType = "station", H.station = Just "The Jazz Groove"}
      (result, _) <- withLive reply (playingTrack 1 >=> withLiveState (\l -> l{D.nowPlaying = onAir <$> l.nowPlaying}) >=> call (HeosQueue Nothing Nothing))
      take 1 (T.lines (said result)) `shouldBe` ["75 tracks in the queue, none of them playing."]

    -- The music plays, and the device refuses to name the track. It may well
    -- be one of these.
    it "does not say that none of them plays when the track is not known" $ do
      reply <- queued
      (result, _) <- withLive reply (call (HeosQueue Nothing Nothing))
      let lines' = T.lines (said result)
      take 1 lines' `shouldBe` ["75 tracks in the queue. Music plays, but the device does not tell which track it is."]
      length lines' `shouldBe` 12

    it "says when the queue is empty" $ do
      let empty = scripted [("player/get_queue", "{\"heos\": {\"command\": \"player/get_queue\", \"result\": \"success\", \"message\": \"pid=1\"}, \"payload\": []}\r\n")]
      (result, _) <- withLive empty (call (HeosQueue Nothing Nothing))
      result.toolResultIsError `shouldBe` False
      said result `shouldBe` "The queue is empty."

    it "jump plays the track with the number given" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_queue" [("change", "jump"), ("numbers", toJSON [5 :: Int])])
      fmap said result `shouldBe` Right "Jumped to track 5."
      sent cmds `shouldBe` [("player/play_queue", "pid=1&qid=5")]

    it "remove takes the track with the number given out of the queue" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_queue" [("change", "remove"), ("numbers", toJSON [3 :: Int])])
      fmap said result `shouldBe` Right "Removed 1 track(s) from queue."
      sent cmds `shouldBe` [("player/remove_from_queue", "pid=1&qid=3")]

    -- One command for all of them: removed one by one, the numbers would
    -- shift after the first and the second would hit the wrong track.
    it "remove takes several numbers out in one command" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_queue" [("change", "remove"), ("numbers", toJSON [6, 7 :: Int])])
      fmap said result `shouldBe` Right "Removed 2 track(s) from queue."
      sent cmds `shouldBe` [("player/remove_from_queue", "pid=1&qid=6,7")]

    it "jump with several numbers is a tool error, and the device hears nothing" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_queue" [("change", "jump"), ("numbers", toJSON [4, 5 :: Int])])
      fmap (.toolResultIsError) result `shouldBe` Right True
      sent cmds `shouldBe` []

    it "remove with an empty list is a tool error too" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_queue" [("change", "remove"), ("numbers", toJSON ([] :: [Int]))])
      fmap (.toolResultIsError) result `shouldBe` Right True
      sent cmds `shouldBe` []

    it "clear empties the queue and needs no number" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_queue" [("change", "clear")])
      fmap said result `shouldBe` Right "Queue is now empty."
      sent cmds `shouldBe` [("player/clear_queue", "pid=1")]

    it "jump or remove without a number is a tool error, and the device hears nothing" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_queue" [("change", "remove")])
      fmap (.toolResultIsError) result `shouldBe` Right True
      sent cmds `shouldBe` []

    it "a number alone changes nothing: the queue is listed" $ do
      reply <- queued
      (result, cmds) <- withLive reply (\d -> callJson d "heos_queue" [("numbers", toJSON [3 :: Int])])
      fmap (.toolResultIsError) result `shouldBe` Right False
      sent cmds `shouldBe` [("player/get_queue", "pid=1")]

    it "a number the device does not have comes back as its refusal" $ do
      let refusing = scripted [("player/play_queue", failReply "player/play_queue" "eid=9&text=Parameter out of range")]
      (result, _) <- withLive refusing (\d -> callJson d "heos_queue" [("change", "jump"), ("numbers", toJSON [99 :: Int])])
      fmap (.toolResultIsError) result `shouldBe` Right True

  describe "heos_play_music" $ do
    it "searches, replaces the queue with the best match and says what plays" $ do
      reply <- searching
      (result, cmds) <- withLive reply (call (HeosPlayMusic "Ok Computer" Nothing Nothing Nothing))
      said result `shouldBe` "Playing ok computer by Sef, from lieve monsters. It took 0 s."
      result.toolResultIsError `shouldBe` False
      map fst (sent cmds) `shouldBe` ["browse/search", "browse/add_to_queue"]
      snd (sent cmds !! 0) `shouldBe` "sid=10&search=Ok Computer&scid=3"
      snd (sent cmds !! 1) `shouldSatisfy` ("aid=4" `BS.isSuffixOf`)

    it "searches by the kind given" $ do
      reply <- searching
      (_, cmds) <- withLive reply (call (HeosPlayMusic "chill" (Just Playlist) Nothing Nothing))
      take 1 (sent cmds) `shouldBe` [("browse/search", "sid=10&search=chill&scid=6")]

    it "play_next puts the match after the current track" $ do
      reply <- searching
      (result, cmds) <- withLive reply (call (HeosPlayMusic "Ok Computer" Nothing Nothing (Just PlayNext)))
      said result `shouldSatisfy` ("Will play next: " `T.isPrefixOf`)
      snd (sent cmds !! 1) `shouldSatisfy` ("aid=2" `BS.isSuffixOf`)

    -- "Play Radiohead": the artist's own tracks container, not nothing.
    it "plays an artist as their tracks" $ do
      artists <- fixture "search_artist.json"
      inside <- fixture "tidal_artist.json"
      (result, cmds) <- withLive (scripted [("browse/search", artists), ("browse/browse", inside)]) (call (HeosPlayMusic "Radiohead" (Just Artist) Nothing Nothing))
      said result `shouldBe` "Playing Radiohead. It took 0 s."
      sent cmds
        `shouldBe` [ ("browse/search", "sid=10&search=Radiohead&scid=1")
                   , ("browse/browse", "sid=10&cid=LIBARTIST-64518")
                   , ("browse/add_to_queue", "pid=1&sid=10&cid=LIBARTIST-Tracks-64518&aid=4")
                   ]

    -- Nothing played: an error, so the agent does not tell the user it did.
    it "nothing found is a tool error, and nothing is queued" $ do
      (result, cmds) <- withLive (scripted [("browse/search", emptySearch)]) (call (HeosPlayMusic "zzz" Nothing Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      said result `shouldSatisfy` ("Nothing found on Tidal for \"zzz\"" `T.isPrefixOf`)
      map fst (sent cmds) `shouldBe` ["browse/search"]

    -- The device is asked once more before that is said: it may have been too
    -- busy to tell at the start.
    it "no service that can be searched is a tool error, and nothing is searched or queued" $ do
      replies <- catalogueReplies "{\"heos\": {\"command\": \"browse/get_search_criteria\", \"result\": \"success\", \"message\": \"\"}, \"payload\": []}\r\n"
      (result, cmds) <- withLive (scripted replies) (unsearchable >=> call (HeosPlayMusic "x" Nothing Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      said result `shouldBe` "The device has no music service that can be searched."
      let asked = map fst (sent cmds)
      filter (== "browse/get_music_sources") asked `shouldBe` ["browse/get_music_sources"]
      asked `shouldNotContain` ["browse/search"]
      asked `shouldNotContain` ["browse/add_to_queue"]

    -- The device was busy when heosd started, and did not tell how to search
    -- Tidal. Now it is not busy any more.
    it "finds the music when the device could not tell at the start how to search" $ do
      replies <- fixture "search_criteria.json" >>= catalogueReplies
      results <- fixture "search_ok_computer.json"
      (result, cmds) <- withLive (scripted (("browse/search", results) : replies)) $ \d -> do
        _ <- unsearchable d
        _ <- call (HeosSearch "Ok Computer" Nothing Nothing) d
        call (HeosPlayMusic "Ok Computer" Nothing Nothing Nothing) d
      said result `shouldSatisfy` ("Playing ok computer by Sef" `T.isPrefixOf`)
      -- Asked once: after that it is known.
      length (filter ((== "browse/get_music_sources") . fst) (sent cmds)) `shouldBe` 1

    it "says that the device does not answer, and not that there is no service" $ do
      let silent line = if commandPath line == "browse/get_music_sources" then "" else replyTo line
          playing line = if commandPath line == "player/get_players" then playersLine else silent line
      (result, _) <- withLive playing (unsearchable >=> call (HeosPlayMusic "x" Nothing Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      said result `shouldSatisfy` ("did not answer in time" `T.isInfixOf`)

    it "a refusal comes back as a tool error in the device's words" $ do
      reply <- searching
      let refusing line
            | commandPath line == "browse/add_to_queue" = failReply "browse/add_to_queue" "eid=14&text=cannot play"
            | otherwise = reply line
      (result, _) <- withLive refusing (call (HeosPlayMusic "Ok Computer" Nothing Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      said result `shouldBe` "The player refused: cannot play."

  describe "heos_search" $ do
    it "lists at most ten matches, one per line, and plays nothing" $ do
      reply <- searching
      (result, cmds) <- withLive reply (call (HeosSearch "Ok Computer" Nothing Nothing))
      length (T.lines (said result)) `shouldBe` 10
      take 1 (T.lines (said result)) `shouldBe` ["ok computer by Sef, from lieve monsters [10:track:443242295]"]
      map fst (sent cmds) `shouldBe` ["browse/search"]

    it "finds artists by name" $ do
      artists <- fixture "search_artist.json"
      (result, _) <- withLive (scripted [("browse/search", artists)]) (call (HeosSearch "Radiohead" (Just Artist) Nothing))
      T.lines (said result)
        `shouldBe` [ "Radiohead [10:artist:LIBARTIST-64518]"
                   , "Smashing Pumpkins [10:artist:LIBARTIST-27807]"
                   , "Thom Yorke [10:artist:LIBARTIST-3544256]"
                   , "Portishead [10:artist:LIBARTIST-27441]"
                   , "The Verve [10:artist:LIBARTIST-10847]"
                   ]

    -- The id is what heos_play_found takes: it must read back as the very
    -- thing the line describes, with no search in between.
    it "every line ends with an id that reads back as something playable" $ do
      reply <- searching
      (result, _) <- withLive reply (call (HeosSearch "Ok Computer" Nothing Nothing))
      let idOf = T.dropEnd 1 . snd . T.breakOnEnd "["
      map (fmap renderPlayable . decodePlayable . idOf) (T.lines (said result))
        `shouldSatisfy` all (/= Nothing)

    -- Unlike play_music, an empty search is an answer, not a failure.
    it "nothing found is an answer, not an error" $ do
      (result, _) <- withLive (scripted [("browse/search", emptySearch)]) (call (HeosSearch "zzz" Nothing Nothing))
      result.toolResultIsError `shouldBe` False

    it "takes the service by its name, as heos_play_music does" $ do
      reply <- searching
      (results, cmds) <- withLive reply $ \d -> do
        let named = [("query", "x"), ("service", "qobuz")]
        traverse (\tool -> callJson (d :: DeviceEnv) tool named) ["heos_search", "heos_play_music"]
      map (fmap (.toolResultIsError)) results `shouldBe` [Right True, Right True]
      map (fmap (T.isInfixOf "\"qobuz\"" . said)) results `shouldBe` [Right True, Right True]
      cmds `shouldBe` []

  describe "heos_services" $ do
    it "lists the services when given nothing" $ do
      reply <- searching
      (result, _) <- withLive reply (\d -> callJson d "heos_services" [])
      fmap said result `shouldBe` Right "Tidal: signed in, the default."

    it "makes a service the default" $ do
      reply <- searching
      (result, _) <- withLive reply (\d -> callJson d "heos_services" [("makeDefault", "tidal")])
      fmap said result `shouldBe` Right "Tidal is searched by default from now on."

    it "a service that is not there is a tool error" $ do
      (result, _) <- withLive replyTo (call (HeosServices (Just "Spotify")))
      result.toolResultIsError `shouldBe` True

  describe "heos_search_radio" $ do
    it "lists the stations, one per line with the id, and plays nothing" $ do
      stations <- fixture "search_station.json"
      (result, cmds) <- withLive (searchReplying stations) (\d -> callJson d "heos_search_radio" [("query", "jazz")])
      fmap (take 2 . T.lines . said) result `shouldBe` Right ["One Jazz [s328971]", "Rádio Bossa Jazz Brasil [s182075]"]
      sent cmds `shouldBe` [("browse/search", "sid=3&search=jazz&scid=4")]

    it "lists no more than the settings allow" $ do
      stations <- fixture "search_station.json"
      (result, _) <- withLive (searchReplying stations) (callWith limits{searchResAmount = 3} (HeosSearchRadio "jazz"))
      length (T.lines (said result)) `shouldBe` 3

    it "nothing found is an answer that names the query, not an error" $ do
      (result, _) <- withLive (searchReplying emptySearch) (call (HeosSearchRadio "zzz"))
      result.toolResultIsError `shouldBe` False
      said result `shouldSatisfy` ("\"zzz\"" `T.isInfixOf`)

  describe "heos_play_radio" $ do
    let startsPlaying sendEvent line =
          when (commandPath line == "browse/play_stream") $
            sendEvent (eventLine "player_state_changed" "pid=1&state=play")

    it "plays the station by its id alone, without a search" $ do
      (result, cmds) <- withFakeDeviceAfter startsPlaying Nothing replyTo (\d -> callJson d "heos_play_radio" [("stationId", "s138946")])
      fmap said result `shouldBe` Right "Playing."
      sent cmds `shouldBe` [("browse/play_stream", "pid=1&sid=3&mid=s138946")]

    it "switches the device on first" $ do
      amp <- statefulAmp Off
      ((result, _), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDeviceAfter startsPlaying (Just conn) replyTo (call (HeosPlayRadio "s138946"))
      said result `shouldBe` "Playing."
      lines' `shouldBe` ["PW?", "PWON"]

    it "a refusal comes back as a tool error in the device's words" $ do
      let refusing = scripted [("browse/play_stream", failReply "browse/play_stream" "eid=14&text=cannot play")]
      (result, _) <- withLive refusing (call (HeosPlayRadio "nonsense"))
      result.toolResultIsError `shouldBe` True
      said result `shouldBe` "The player refused: cannot play."

  -- The agent picked lines from a search and sends their ids back. Nothing
  -- is searched: what plays is exactly what the ids name, in their order.
  describe "heos_play_found" $ do
    it "replace: the first replaces the queue, the rest follow it" $ do
      (result, cmds) <- withLive replyTo (call (HeosPlayFound [kidA, okComputer] (Just Replace)))
      result.toolResultIsError `shouldBe` False
      added cmds
        `shouldBe` [ ("browse/add_to_queue", "pid=1&sid=10&cid=LIBALBUM-67890&aid=4")
                   , ("browse/add_to_queue", "pid=1&sid=10&cid=LIBALBUM-58990510&aid=3")
                   ]

    it "with no mode it replaces" $ do
      (_, cmds) <- withLive replyTo (call (HeosPlayFound [kidA] Nothing))
      added cmds `shouldBe` [("browse/add_to_queue", "pid=1&sid=10&cid=LIBALBUM-67890&aid=4")]

    -- An id names an album, not its title, and the agent has to tell the
    -- user what plays. So once the music has started the device is asked
    -- what began, after everything is queued, and the answer names it.
    it "replace: says which track began to play" $ do
      playing <- ourFixture "now_playing.json"
      let reply = scripted [("player/get_now_playing_media", playing)]
      (result, cmds) <- withLive reply (call (HeosPlayFound [kidA, okComputer] Nothing))
      said result
        `shouldBe` "Playing Lebanese Blonde by Thievery Corporation, from Comfort Zone 01 - Luxury Downtempo Grooves (Digitally Remastered Version). It took 0 s."
      map fst (sent cmds) `shouldBe` ["browse/add_to_queue", "browse/add_to_queue", "player/get_now_playing_media"]

    -- The device may not know the track yet. The count is still true.
    it "replace: a device that names no track gets the count instead" $ do
      (result, _) <- withLive replyTo (call (HeosPlayFound [kidA, okComputer] Nothing))
      said result `shouldBe` "Playing 2 item(s). It took 0 s."

    -- The music plays, only its name cannot be read: that is no failure.
    it "replace: a track that cannot be read gets the count too" $ do
      let strange = "{\"heos\": {\"command\": \"player/get_now_playing_media\", \"result\": \"success\", \"message\": \"pid=1\"}, \"payload\": {\"type\": \"hologram\"}}\r\n"
      (result, _) <- withLive (scripted [("player/get_now_playing_media", strange)]) (call (HeosPlayFound [kidA] Nothing))
      said result `shouldBe` "Playing 1 item(s). It took 0 s."

    -- Queued music does not start now: what plays is the old track, and
    -- naming it would be a lie. Nothing is asked.
    it "append and play_next do not ask what plays" $ do
      playing <- ourFixture "now_playing.json"
      let reply = scripted [("player/get_now_playing_media", playing)]
      (result, cmds) <- withLive reply (call (HeosPlayFound [kidA] (Just Append)))
      said result `shouldBe` "Added to the end of the queue: 1 item(s)."
      map fst (sent cmds) `shouldBe` ["browse/add_to_queue"]

    it "append: all go to the end, in the order given" $ do
      (result, cmds) <- withLive replyTo (call (HeosPlayFound [kidA, okComputer] (Just Append)))
      said result `shouldBe` "Added to the end of the queue: 2 item(s)."
      sent cmds
        `shouldBe` [ ("browse/add_to_queue", "pid=1&sid=10&cid=LIBALBUM-67890&aid=3")
                   , ("browse/add_to_queue", "pid=1&sid=10&cid=LIBALBUM-58990510&aid=3")
                   ]

    -- Each one lands right after the playing track and pushes the earlier
    -- ones back, so the last is sent first. Sent in the order given, with
    -- the rest to the end, the old queue would sit between the first and
    -- the second.
    it "play_next: all go after the current track, the last one first" $ do
      (result, cmds) <- withLive replyTo (call (HeosPlayFound [kidA, okComputer, karmaPolice] (Just PlayNext)))
      said result `shouldBe` "Will play next: 3 item(s)."
      sent cmds
        `shouldBe` [ ("browse/add_to_queue", "pid=1&sid=10&mid=58990516&aid=2")
                   , ("browse/add_to_queue", "pid=1&sid=10&cid=LIBALBUM-58990510&aid=2")
                   , ("browse/add_to_queue", "pid=1&sid=10&cid=LIBALBUM-67890&aid=2")
                   ]

    it "a track goes by its own id" $ do
      (_, cmds) <- withLive replyTo (call (HeosPlayFound [karmaPolice] Nothing))
      added cmds `shouldBe` [("browse/add_to_queue", "pid=1&sid=10&mid=58990516&aid=4")]

    -- The whole point of the id: the line the agent read in the search is
    -- enough to play that very thing.
    it "plays what the search listed, by the id at the end of its line" $ do
      reply <- searching
      (found, _) <- withLive reply (call (HeosSearch "Ok Computer" Nothing Nothing))
      let picked = [T.dropEnd 1 (T.takeWhileEnd (/= '[') l) | l <- take 1 (T.lines (said found))]
      (_, cmds) <- withLive replyTo (call (HeosPlayFound picked Nothing))
      added cmds `shouldBe` [("browse/add_to_queue", "pid=1&sid=10&mid=443242295&aid=4")]

    -- Half a request played is worse than none: the agent would report it
    -- as done.
    it "one unreadable id is a tool error, and nothing is queued" $ do
      (result, cmds) <- withLive replyTo (call (HeosPlayFound [kidA, "Kid A", okComputer] Nothing))
      result.toolResultIsError `shouldBe` True
      cmds `shouldBe` []

    it "no ids is a tool error, and nothing is sent" $ do
      (result, cmds) <- withLive replyTo (call (HeosPlayFound [] Nothing))
      result.toolResultIsError `shouldBe` True
      cmds `shouldBe` []

    it "wakes the device when the music is to start now" $ do
      amp <- statefulAmp Off
      ((result, cmds), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (call (HeosPlayFound [kidA] Nothing))
      result.toolResultIsError `shouldBe` False
      lines' `shouldBe` ["PW?", "PWON"]
      map fst (added cmds) `shouldBe` ["browse/add_to_queue"]

    it "leaves the device alone when the music only goes to the queue" $ do
      amp <- statefulAmp Off
      (_, lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (call (HeosPlayFound [kidA, okComputer] (Just PlayNext)))
      lines' `shouldBe` []

    it "does not wake it for ids it cannot read" $ do
      amp <- statefulAmp Off
      (_, lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (call (HeosPlayFound ["nonsense"] Nothing))
      lines' `shouldBe` []

  describe "the id of a found thing" $ do
    it "is its service, what it is, and its address there" $ do
      renderPlayable (PlayContainer (SourceId 10) (ContainerId "LIBALBUM-58990510")) `shouldBe` "10:container:LIBALBUM-58990510"
      renderPlayable (PlayTrack (SourceId 10) (MediaId "58990516")) `shouldBe` "10:track:58990516"
      renderPlayable (PlayArtist (SourceId 30) (ContainerId "43840-TYPE-artist")) `shouldBe` "30:artist:43840-TYPE-artist"

    it "reads back as what it was written from" $
      forAll genPlayable $
        \p -> decodePlayable (renderPlayable p) === Just p

    -- An empty address would otherwise go to the device.
    it "refuses what heos_search did not write" $
      forM_ ["", "10", "10:track", "10:track:", "10::7", ":track:7", "tidal:track:7", "10:album:7", "10:LIBALBUM-1"] $ \text ->
        decodePlayable text `shouldBe` Nothing

  describe "heos_transport" $ do
    it "next and previous are not mixed up" $ do
      (_, cmds) <- withLive replyTo (\d -> call (HeosTransport Next) d >> call (HeosTransport Previous) d)
      map fst (sent cmds) `shouldBe` ["player/play_next", "player/play_previous"]

    it "play resumes" $ do
      (result, cmds) <- withLive replyTo (call (HeosTransport Play))
      said result `shouldBe` "Playing."
      sent cmds `shouldBe` [("player/set_play_state", "pid=1&state=play")]

    -- A paused device: the answer comes only after the device said it plays.
    it "play on a paused device waits for the device to say it plays" $ do
      let starts sendEvent line =
            when (commandPath line == "player/set_play_state") $
              sendEvent (eventLine "player_state_changed" "pid=1&state=play")
      (result, cmds) <-
        withFakeDeviceAfter starts Nothing replyTo $
          withLiveState (\l -> l{D.playState = H.Pause}) >=> call (HeosTransport Play)
      said result `shouldBe` "Playing."
      sent cmds `shouldBe` [("player/set_play_state", "pid=1&state=play")]

  -- The device here is the fake amplifier on the telnet line: it answers
  -- PWON or PWSTANDBY and remembers what it was switched to.
  describe "heos_power" $ do
    it "on switches the device on" $ do
      amp <- statefulAmp Off
      ((result, _), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (askPower "on")
      said result `shouldBe` "Turned power on."
      lines' `shouldBe` ["PWON"]

    it "off puts it to standby" $ do
      amp <- statefulAmp On
      ((result, _), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (askPower "off")
      said result `shouldBe` "Turned power off."
      lines' `shouldBe` ["PWSTANDBY"]

    it "read tells the state and changes nothing" $ do
      amp <- statefulAmp Off
      ((result, cmds), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (askPower "read")
      said result `shouldBe` "Device is in standby mode."
      lines' `shouldBe` ["PW?"]
      cmds `shouldBe` []

    it "read says when it is on" $ do
      amp <- statefulAmp On
      ((result, _), _) <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) replyTo (askPower "read")
      said result `shouldBe` "Device is on."

    it "without a telnet line it is a tool error" $ do
      (result, cmds) <- withLive replyTo (askPower "on")
      result.toolResultIsError `shouldBe` True
      cmds `shouldBe` []

  -- The shortest timer is a minute, so no test waits for one set by a call:
  -- what its thread does then is checked on its own.
  describe "heos_sleep" $ do
    it "sets a timer, and the device hears nothing yet" $ do
      timer <- noTimer
      (result, cmds) <- withLive replyTo (callSharing timer (HeosSleep 30))
      said result `shouldBe` "Music will stop in 30 min. Call again with 0 to cancel."
      cmds `shouldBe` []
      Just set <- readMVar timer
      poll set.thread >>= (`shouldSatisfy` isNothing)
      cancel set.thread

    it "is read from {\"minutes\": 0}" $ do
      (result, _) <- withLive replyTo (\d -> callJson d "heos_sleep" [("minutes", Number 0)])
      ((.toolResultIsError) <$> result) `shouldBe` Right False

    it "heos_status tells how long is left" $ do
      timer <- noTimer
      (result, _) <- withLive replyTo $ \d -> callSharing timer (HeosSleep 30) d >> callSharing timer HeosStatus d
      said result `shouldSatisfy` ("Sleep in 30 min." `T.isInfixOf`)
      readMVar timer >>= mapM_ (cancel . (.thread))

    -- 61 seconds are more than a minute, so they read as 2.
    it "heos_status rounds the time left up" $ do
      thread <- waiting
      timer <- timerDue 61 thread
      (result, _) <- withLive replyTo (callSharing timer HeosStatus)
      said result `shouldSatisfy` ("Sleep in 2 min." `T.isInfixOf`)
      cancel thread

    -- The time has come, but the device refuses, and the timer keeps trying.
    it "heos_status never counts below zero" $ do
      thread <- waiting
      timer <- timerDue (-90) thread
      (result, _) <- withLive replyTo (callSharing timer HeosStatus)
      said result `shouldSatisfy` ("Sleep in 0 min." `T.isInfixOf`)
      cancel thread

    it "heos_status is silent about a timer that has finished" $ do
      thread <- async (pure ())
      wait thread
      timer <- timerDue (-60) thread
      (result, _) <- withLive replyTo (idle >=> callSharing timer HeosStatus)
      said result `shouldBe` "Nothing is playing. Volume 15. Repeat off. Shuffle off."

    it "0 stops the timer's thread and forgets it" $ do
      thread <- waiting
      timer <- timerDue 600 thread
      (result, cmds) <- withLive replyTo (callSharing timer (HeosSleep 0))
      result.toolResultIsError `shouldBe` False
      cmds `shouldBe` []
      poll thread >>= (`shouldSatisfy` isJust)
      isNothing <$> readMVar timer `shouldReturn` True

    it "0 without a timer is not an error" $ do
      (result, _) <- withLive replyTo (call (HeosSleep 0))
      result.toolResultIsError `shouldBe` False

    it "a new timer stops the thread of the old one" $ do
      old <- waiting
      timer <- timerDue 600 old
      _ <- withLive replyTo (callSharing timer (HeosSleep 30))
      poll old >>= (`shouldSatisfy` isJust)
      Just new <- readMVar timer
      poll new.thread >>= (`shouldSatisfy` isNothing)
      cancel new.thread

    it "a negative number is a tool error, and the timer set before stays" $ do
      thread <- waiting
      timer <- timerDue 600 thread
      (result, _) <- withLive replyTo (callSharing timer (HeosSleep (-5)))
      result.toolResultIsError `shouldBe` True
      poll thread >>= (`shouldSatisfy` isNothing)
      cancel thread

    -- In the middle of a song, and the volume stays as it is.
    it "stops the music when the time has come, and not before" $ do
      ((early, late), cmds) <- withLive replyTo $ \d -> do
        due <- addUTCTime 0.4 <$> getCurrentTime
        thread <- async (stopMusicAt mempty (pure d) (PlayerId 1) due)
        threadDelay 150_000
        early <- (.live.playState) <$> readTVarIO d.state
        bounded (wait thread)
        late <- (.live.playState) <$> readTVarIO d.state
        pure (early, late)
      (early, late) `shouldBe` (H.Play, H.Stop)
      changes cmds `shouldBe` [("player/set_play_state", "pid=1&state=stop")]

    -- The timer was set for the kitchen. After a reconnect the connection
    -- may have another player of the home.
    it "stops the player it was set for, whichever the connection has now" $ do
      (_, cmds) <- withLive replyTo (goesOff 0 (PlayerId 2))
      sent cmds `shouldBe` [("player/get_play_state", "pid=2"), ("player/set_play_state", "pid=2&state=stop")]

    -- A paused song would lose its place, and a sleeping amplifier might
    -- wake up.
    it "leaves a device alone that plays nothing" $
      forM_ [H.Pause, H.Stop] $ \state -> do
        (_, cmds) <- withLive replyTo (withLiveState (\l -> l{D.playState = state}) >=> goesOff 0 (PlayerId 1))
        changes cmds `shouldBe` []

    -- Nobody is awake to ask again. At first there is no connection, then
    -- the device is busy: only the third try goes through.
    it "tries again when the music cannot be stopped at that moment" $ do
      away <- newIORef True
      (spy, logged) <- capturing
      let busy line
            | commandPath line == "player/set_play_state" && numberAfter "SEQUENCE=" line == 1 = failReply "player/set_play_state" "eid=13&text=Processing previous command"
            | otherwise = replyTo line
          getDevice d = atomicModifyIORef' away (False,) >>= \gone -> if gone then throwIO Unavailable else pure d
      (_, cmds) <- withLive busy $ \d ->
        getCurrentTime >>= bounded . stopMusicAt spy (getDevice d) (PlayerId 1)
      changes cmds `shouldBe` replicate 2 ("player/set_play_state", "pid=1&state=stop")
      length . complaints <$> logged `shouldReturn` 1

    -- A laptop shut at 23:00 and opened the next evening must not silence a
    -- party.
    it "stops the music up to an hour late, and no later" $
      forM_ [(3500, [("player/set_play_state", "pid=1&state=stop")]), (3700, [])] $ \(late, expected) -> do
        (_, cmds) <- withLive replyTo (goesOff late (PlayerId 1))
        changes cmds `shouldBe` expected

    it "0 cancels the timer while the device is away" $ do
      thread <- waiting
      timer <- timerDue 600 thread
      result <- handleTool mempty limits onTidal (throwIO Unavailable) timer anonymousContext (HeosSleep 0)
      said result `shouldBe` "Sleep timer was disabled."
      poll thread >>= (`shouldSatisfy` isJust)

    -- The device is silent, and the timer waits for its answer.
    it "0 ends a timer that keeps trying, and answers at once" $ do
      (result, _) <- withLive (const "") $ \d -> do
        thread <- async $ getCurrentTime >>= stopMusicAt mempty (pure d) (PlayerId 1)
        timer <- timerDue 0 thread
        threadDelay 100_000
        poll thread >>= (`shouldSatisfy` isNothing)
        bounded (callSharing timer (HeosSleep 0) d) <* (poll thread >>= (`shouldSatisfy` isJust))
      said result `shouldBe` "Sleep timer was disabled."

    -- Whose music to stop is settled when the timer is set, so there has to
    -- be a player. The one set before stays: it is better than none.
    it "cannot be set while the device is away, and the timer set before stays" $ do
      thread <- waiting
      timer <- timerDue 600 thread
      result <- handleTool mempty limits onTidal (throwIO Unavailable) timer anonymousContext (HeosSleep 30)
      result.toolResultIsError `shouldBe` True
      poll thread >>= (`shouldSatisfy` isNothing)
      cancel thread

    -- Started by the client, heosd ends with it, and a laptop falls asleep
    -- by itself: the music would play till morning. The daemon runs where
    -- neither happens.
    it "says what the timer needs when it was started by the client" $ do
      let answer held = do
            timer <- noTimer
            (result, _) <- withLive replyTo $ \d -> handleTool mempty held onTidal (pure d) timer anonymousContext (HeosSleep 30)
            readMVar timer >>= mapM_ (cancel . (.thread))
            pure (said result)
      answer limits{timerEndsWithClient = True} `shouldReturn` "Music will stop in 30 min. Call again with 0 to cancel. This works only while this app stays open and the computer does not go to sleep: tell the user."
      answer limits `shouldReturn` "Music will stop in 30 min. Call again with 0 to cancel."

  -- The device takes repeat and shuffle only in one command, so what the
  -- agent leaves out is filled in from the cache.
  describe "heos_play_mode" $ do
    it "sets both" $ do
      (result, cmds) <- withLive replyTo (\d -> callJson d "heos_play_mode" [("repeat", "all"), ("shuffle", "on")])
      fmap said result `shouldBe` Right "Repeating the queue. Shuffle on."
      sent cmds `shouldBe` [("player/set_play_mode", "pid=1&repeat=on_all&shuffle=on")]

    it "repeat alone leaves shuffle on" $ do
      (result, cmds) <- withLive replyTo (inMode H.RepeatOff On >=> \d -> callJson d "heos_play_mode" [("repeat", "one")])
      fmap said result `shouldBe` Right "Repeating this track. Shuffle on."
      sent cmds `shouldBe` [("player/set_play_mode", "pid=1&repeat=on_one&shuffle=on")]

    it "shuffle alone leaves the queue repeating" $ do
      (result, cmds) <- withLive replyTo (inMode H.RepeatAll On >=> \d -> callJson d "heos_play_mode" [("shuffle", "off")])
      fmap said result `shouldBe` Right "Repeating the queue. Shuffle off."
      sent cmds `shouldBe` [("player/set_play_mode", "pid=1&repeat=on_all&shuffle=off")]

    it "no_repeat switches repeat off, and says so" $ do
      (result, cmds) <- withLive replyTo (inMode H.RepeatAll Off >=> \d -> callJson d "heos_play_mode" [("repeat", "no_repeat")])
      fmap said result `shouldBe` Right "Repeat off. Shuffle off."
      sent cmds `shouldBe` [("player/set_play_mode", "pid=1&repeat=off&shuffle=off")]

    it "with no arguments tells the current mode and changes nothing" $ do
      (result, cmds) <- withLive replyTo (inMode H.RepeatOne On >=> \d -> callJson d "heos_play_mode" [])
      fmap said result `shouldBe` Right "Repeating this track. Shuffle on."
      cmds `shouldBe` []

    it "a refusal by the device is a tool error" $ do
      let refusing = scripted [("player/set_play_mode", failReply "player/set_play_mode" "eid=9&text=Parameter out of range")]
      (result, _) <- withLive refusing (\d -> callJson d "heos_play_mode" [("repeat", "all")])
      fmap (.toolResultIsError) result `shouldBe` Right True

  -- The cached volume is 15.
  describe "heos_playlists" $ do
    it "lists the saved playlists, each with an id heos_play_found takes" $ do
      (result, cmds) <- withLive (saved [("Evening", "11"), ("Jazz", "12")]) (\d -> callJson d "heos_playlists" [])
      fmap said result `shouldBe` Right "Evening [1025:container:11]\nJazz [1025:container:12]"
      sent cmds `shouldBe` [("browse/browse", "sid=1025")]
      (_, played) <- withLive replyTo (call (HeosPlayFound ["1025:container:11"] (Just Append)))
      sent played `shouldBe` [("browse/add_to_queue", "pid=1&sid=1025&cid=11&aid=3")]

    it "says when nothing is saved" $ do
      (result, _) <- withLive (saved []) (\d -> callJson d "heos_playlists" [])
      fmap said result `shouldBe` Right "No playlists are saved on the device."

    -- The agent may write "evening" for "Evening": from the list it sees
    -- which one is meant.
    it "a name alone still lists them all" $ do
      (result, _) <- withLive (saved [("Evening", "11"), ("Jazz", "12")]) (\d -> callJson d "heos_playlists" [("name", "evening")])
      fmap said result `shouldBe` Right "Evening [1025:container:11]\nJazz [1025:container:12]"

    it "save keeps the queue under the name given" $ do
      reply <- savedAndQueued [("Jazz", "12")]
      (result, cmds) <- withLive reply (\d -> callJson d "heos_playlists" [("edit", "save"), ("name", "Evening")])
      fmap said result `shouldBe` Right "The queue is saved as \"Evening\"."
      filter ((== "player/save_queue") . fst) (sent cmds) `shouldBe` [("player/save_queue", "pid=1&name=Evening")]

    -- Found in a live test: the device takes the same name twice, and then
    -- neither of the two can be deleted by name.
    it "save refuses a name that is taken" $ do
      reply <- savedAndQueued [("Evening", "11")]
      (result, cmds) <- withLive reply (\d -> callJson d "heos_playlists" [("edit", "save"), ("name", "Evening")])
      fmap (.toolResultIsError) result `shouldBe` Right True
      fmap said result `shouldSatisfy` either (const False) ("already exists" `T.isInfixOf`)
      map fst (sent cmds) `shouldNotContain` ["player/save_queue"]

    -- Found in a live test: the device answers "System error" to an empty
    -- queue, and makes an empty playlist all the same.
    it "save refuses an empty queue" $ do
      let empty = scripted [("player/get_queue", "{\"heos\": {\"command\": \"player/get_queue\", \"result\": \"success\", \"message\": \"pid=1\"}, \"payload\": []}\r\n"), ("browse/browse", saved [] "heos://browse/browse?sid=1025")]
      (result, cmds) <- withLive empty (\d -> callJson d "heos_playlists" [("edit", "save"), ("name", "Evening")])
      fmap (.toolResultIsError) result `shouldBe` Right True
      fmap said result `shouldSatisfy` either (const False) ("queue is empty" `T.isInfixOf`)
      map fst (sent cmds) `shouldNotContain` ["player/save_queue"]

    it "delete finds the playlist by its name and deletes it by its id" $ do
      (result, cmds) <- withLive (saved [("Evening", "11"), ("Jazz", "12")]) (\d -> callJson d "heos_playlists" [("edit", "delete"), ("name", "Jazz")])
      fmap said result `shouldBe` Right "Playlist \"Jazz\" was deleted."
      sent cmds `shouldBe` [("browse/browse", "sid=1025"), ("browse/delete_playlist", "sid=1025&cid=12")]

    -- Two playlists named Evening, the 90th and the last of 101. When 100
    -- are read, somebody deletes the first one: the second Evening moves up
    -- to where nobody looks any more, and the other seems to be the only one.
    it "delete deletes nothing when the list has moved while it was read" $ do
      let evenings = someNamed "Evening" [90, 101]
          moving line = shelf (if numberAfter "SEQUENCE=" line == 0 then evenings else drop 1 evenings) line
      (result, cmds) <- withLive moving (\d -> callJson d "heos_playlists" [("edit", "delete"), ("name", "Evening")])
      fmap said result `shouldBe` Right "Several playlists are named \"Evening\". Nothing was deleted."
      map fst (sent cmds) `shouldNotContain` ["browse/delete_playlist"]

    -- The first and the last of 101 are named Jazz, and only the second part
    -- of the list says how long it is.
    it "delete deletes nothing when its namesake is in the second part of the list" $ do
      let (from, to) `instead` reply = let (a, b) = BS.breakSubstring from reply in if BS.null b then a else a <> to <> BS.drop (BS.length from) b
          untold line = if "range=" `BS.isInfixOf` line then shelf jazz line else ("&count=101", "") `instead` shelf jazz line
          jazz = someNamed "Jazz" [1, 101]
      (result, cmds) <- withLive untold (\d -> callJson d "heos_playlists" [("edit", "delete"), ("name", "Jazz")])
      fmap said result `shouldBe` Right "Several playlists are named \"Jazz\". Nothing was deleted."
      map fst (sent cmds) `shouldNotContain` ["browse/delete_playlist"]

    -- The same two, on a device that gives the first hundred whatever it is
    -- asked: the second one is never seen.
    forM_ ["delete", "save"] $ \edit ->
      it (T.unpack edit <> " changes nothing when the device gives only a part of the list") $ do
        queue <- ourFixture "get_queue.json"
        let jazz = someNamed "Jazz" [1, 101]
            deaf line
              | commandPath line == "player/get_queue" = queue
              | commandPath line == "browse/browse" = shelf jazz "heos://browse/browse?sid=1025"
              | otherwise = replyTo line
            name = if edit == "save" then "Blues" else "Jazz"
        (result, cmds) <- withLive deaf (\d -> callJson d "heos_playlists" [("edit", String edit), ("name", name)])
        fmap (.toolResultIsError) result `shouldBe` Right True
        map fst (sent cmds) `shouldNotContain` ["browse/delete_playlist"]
        map fst (sent cmds) `shouldNotContain` ["player/save_queue"]

    -- What is deleted cannot be brought back: in doubt, nothing is.
    forM_
      [ ("no playlist has the name", [("Evening", "11")])
      , ("the name differs in case", [("jazz", "12")])
      , ("the name is only a part", [("Jazz at night", "12")])
      , ("two playlists have the name", [("Jazz", "12"), ("Jazz", "13")])
      ]
      $ \(why, playlists) ->
        it ("delete deletes nothing when " <> why) $ do
          (result, cmds) <- withLive (saved playlists) (\d -> callJson d "heos_playlists" [("edit", "delete"), ("name", "Jazz")])
          fmap (.toolResultIsError) result `shouldBe` Right True
          fmap said result `shouldSatisfy` either (const False) ("Nothing was deleted" `T.isInfixOf`)
          map fst (sent cmds) `shouldBe` ["browse/browse"]

    forM_ ["save", "delete"] $ \edit ->
      it (T.unpack edit <> " without a name is a tool error, and the device hears nothing") $ do
        (result, cmds) <- withLive replyTo (\d -> callJson d "heos_playlists" [("edit", String edit)])
        fmap (.toolResultIsError) result `shouldBe` Right True
        cmds `shouldBe` []

  describe "heos_volume" $ do
    it "with no arguments says the level, and that it is muted" $ do
      (result, cmds) <- withLive replyTo (mutedDevice >=> call (HeosVolume Nothing Nothing Nothing))
      said result `shouldBe` "Muted. Volume 15."
      cmds `shouldBe` []

    it "sets an exact level" $ do
      (result, cmds) <- withLive replyTo (call (HeosVolume (Just 30) Nothing Nothing))
      said result `shouldBe` "Volume 30."
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=30")]

    -- The device's own volume_up takes steps of 1 to 10 only.
    it "changes from the current level by any step, as one set_volume" $ do
      (_, cmds) <- withLive replyTo (call (HeosVolume Nothing (Just (-5)) Nothing))
      changes cmds `shouldBe` [("player/set_volume", "pid=1&level=10")]
      (_, louder) <- withLive replyTo (call (HeosVolume Nothing (Just 20) Nothing))
      changes louder `shouldBe` [("player/set_volume", "pid=1&level=35")]

    it "keeps within 0 and the ceiling" $ do
      (_, low) <- withLive replyTo (call (HeosVolume Nothing (Just (-50)) Nothing))
      (_, high) <- withLive replyTo (call (HeosVolume (Just 80) Nothing Nothing))
      map snd (changes low ++ changes high) `shouldBe` ["pid=1&level=0", "pid=1&level=40"]

    -- The agent asked for 80 and has to learn it got less, or it asks again.
    it "says so when the level stopped at the ceiling" $ do
      (result, _) <- withLive replyTo (call (HeosVolume (Just 80) Nothing Nothing))
      said result `shouldBe` "Volume 40, the ceiling."

    it "a delta stops at the ceiling too" $ do
      (result, cmds) <- withLive replyTo (call (HeosVolume Nothing (Just 30) Nothing))
      said result `shouldBe` "Volume 40, the ceiling."
      changes cmds `shouldBe` [("player/set_volume", "pid=1&level=40")]

    -- The user turned the knob to 45, past the ceiling of 40. "A bit
    -- louder" must not make it quieter, and "a bit quieter" is a bit.
    it "a delta counts from a volume above the ceiling, and does not jump down" $ do
      let at45 = withLiveState (\l -> l{D.volume = 45})
      (louder, up) <- withLive replyTo (at45 >=> call (HeosVolume Nothing (Just 5) Nothing))
      said louder `shouldBe` "Volume 45, the ceiling."
      changes up `shouldBe` [("player/set_volume", "pid=1&level=45")]
      (quieter, down) <- withLive replyTo (at45 >=> call (HeosVolume Nothing (Just (-2)) Nothing))
      said quieter `shouldBe` "Volume 43."
      changes down `shouldBe` [("player/set_volume", "pid=1&level=43")]

    -- The knob was at 45, the agent has just set 5, and the event about it
    -- is still on its way: remembered is 45.
    it "a delta counts from what the device says, not from what is remembered" $ do
      let at5 line = if commandPath line == "player/get_volume" then messageReply "player/get_volume" "pid=1&level=5" else replyTo line
      (result, cmds) <- withLive at5 (withLiveState (\l -> l{D.volume = 45}) >=> call (HeosVolume Nothing (Just (-2)) Nothing))
      said result `shouldBe` "Volume 3."
      changes cmds `shouldBe` [("player/set_volume", "pid=1&level=3")]

    it "the ceiling is the one from the settings" $ do
      (result, cmds) <- withLive replyTo (callWith limits{maxVolume = 25} (HeosVolume (Just 80) Nothing Nothing))
      said result `shouldBe` "Volume 25, the ceiling."
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=25")]

    it "the level wins over the delta" $ do
      (_, cmds) <- withLive replyTo (call (HeosVolume (Just 30) (Just 5) Nothing))
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=30")]

    -- Not a toggle: muting what is muted must not bring the sound back.
    it "mutes outright, after the level" $ do
      (result, cmds) <- withLive replyTo (call (HeosVolume (Just 20) Nothing (Just True)))
      said result `shouldBe` "Muted. Volume 20."
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=20"), ("player/set_mute", "pid=1&state=on")]

    it "unmutes outright" $ do
      (result, cmds) <- withLive replyTo (call (HeosVolume Nothing Nothing (Just False)))
      said result `shouldBe` "Sound on. Volume 15."
      sent cmds `shouldBe` [("player/set_mute", "pid=1&state=off")]

  describe "heos_play_music wakes the device to play" $ do
    it "searches, then switches it on and plays" $ do
      amp <- statefulAmp Off
      found <- searchReplying <$> fixture "search_ok_computer.json"
      ((result, cmds), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) found (call (HeosPlayMusic "Ok Computer" Nothing Nothing Nothing))
      result.toolResultIsError `shouldBe` False
      lines' `shouldBe` ["PW?", "PWON"]
      map commandPath cmds `shouldBe` ["browse/search", "browse/add_to_queue"]

    it "leaves it off when the search finds nothing" $ do
      amp <- statefulAmp Off
      let nothing = searchReplying emptySearch
      ((result, _), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) nothing (call (HeosPlayMusic "zzz" Nothing Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      lines' `shouldBe` []

    -- Music put in the queue does not play yet: no reason to wake anything.
    it "leaves it alone when the music only goes to the queue" $ do
      amp <- statefulAmp Off
      found <- searchReplying <$> fixture "search_ok_computer.json"
      (_, lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) found (call (HeosPlayMusic "Ok Computer" Nothing Nothing (Just Append)))
      lines' `shouldBe` []

  describe "failures" $ do
    -- The device has removed the track, but its answer got lost. Told to "try
    -- again", the agent would remove the next one too.
    it "a change without an answer is not to be repeated blindly" $ do
      let silent line = if commandPath line == "player/remove_from_queue" then "" else replyTo line
      (result, _) <- withLive silent (\d -> callJson d "heos_queue" [("change", "remove"), ("numbers", toJSON [5 :: Int])])
      let told = either (const "") said result
      fmap (.toolResultIsError) result `shouldBe` Right True
      told `shouldSatisfy` ("before you repeat it" `T.isInfixOf`)
      told `shouldSatisfy` (not . ("try again" `T.isInfixOf`) . T.toLower)

    it "no device yet is a tool error that says to try again" $ do
      timer <- noTimer
      result <- handleTool mempty limits onTidal (throwIO Unavailable) timer anonymousContext HeosStatus
      result.toolResultIsError `shouldBe` True
      said result `shouldSatisfy` ("reconnecting" `T.isInfixOf`)

  -- One line per call: what the agent asked for, at Info when it went
  -- through, at Warn with the reason when it did not. The agent still gets
  -- its tool error; the log keeps the exception behind it.
  describe "log" $ do
    it "a call is logged at Info with the tool and its arguments" $ do
      (spy, logged) <- capturing
      timer <- noTimer
      _ <- withLive replyTo (\d -> handleTool spy limits onTidal (pure d) timer anonymousContext (HeosVolume (Just 30) Nothing Nothing))
      entries <- logged
      [msg | (Info, msg) <- entries, "MCP " `isPrefixOf` msg]
        `shouldSatisfy` any ("MCP HeosVolume {level = Just 30" `isPrefixOf`)

    -- getDevice runs inside the logged action: a call that never reached
    -- the device is in the log too.
    it "a call without a device is logged at Warn, and answered as a tool error" $ do
      (spy, logged) <- capturing
      timer <- noTimer
      result <- handleTool spy limits onTidal (throwIO Unavailable) timer anonymousContext HeosStatus
      result.toolResultIsError `shouldBe` True
      entries <- logged
      [msg | (Warn, msg) <- entries] `shouldSatisfy` any ("MCP HeosStatus has failed" `isPrefixOf`)
