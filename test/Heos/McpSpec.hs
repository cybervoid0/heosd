{-# LANGUAGE TemplateHaskell #-}

-- | The MCP tools over a fake device. Two layers: what the agent sees and
--   sends (the derived schema and argument decoding, the same derive line
--   the server uses), and what each call does on the wire and says back.
module Heos.McpSpec (spec) where

import Control.Exception (throwIO)
import Control.Monad ((>=>))
import Data.Aeson (Value (..), toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Device (Catalogue (..), Device)
import Heos.Device qualified as D (LiveState (..))
import Heos.Error (ConnectionError (..))
import Heos.FakeAmp (replyingWith, statefulAmp, withAmp)
import Heos.FakeDevice (commandPath, emptySearch, failReply, fixture, replyTo, scripted, sent, withCatalogue, withFakeDevice, withLive, withLiveState)
import Heos.Logger (Severity (..), capturing)
import Heos.Mcp
import Heos.Operations (getSources)
import Heos.Types (MediaId (..), MusicSource (..), OnOff (..), QueueId (..), SourceId (..))
import Heos.Types qualified as H (Track (..))
import MCP.Server (Content (..), ToolCallHandler, ToolDefinition (..), ToolListHandler, ToolResult (..), anonymousContext)
import MCP.Server.Derive (deriveToolHandlerWithDescription)
import Test.Hspec

-- The tools exactly as the server derives them, over the given device.
toolsFor :: IO Device -> (ToolListHandler, ToolCallHandler)
toolsFor getDevice = $(deriveToolHandlerWithDescription ''HeosTool 'handle descriptions)
 where
  handle = handleTool mempty limits getDevice

-- What the tools are held to in these tests: no louder than 40, no more
-- than 10 search results.
limits :: HeosToolSettings
limits = HeosToolSettings{maxVolume = 40, searchResAmount = 10}

-- The tool definitions as the agent gets them in tools/list.
listed :: IO [ToolDefinition]
listed = fst (toolsFor (fail "tools/list must not touch the device")) anonymousContext

-- A call the way the agent makes it: a tool name and JSON arguments.
callJson :: Device -> Text -> [(Text, Value)] -> IO (Either String ToolResult)
callJson dev name args =
  either (Left . show) Right <$> snd (toolsFor (pure dev)) anonymousContext name (Map.fromList args)

-- A call with the arguments already decoded.
call :: HeosTool -> Device -> IO ToolResult
call = callWith limits

-- The same call under other limits.
callWith :: HeosToolSettings -> HeosTool -> Device -> IO ToolResult
callWith held tool dev = handleTool mempty held (pure dev) anonymousContext tool

-- The device as the tracker leaves it after mute=on came in.
mutedDevice :: Device -> IO Device
mutedDevice = withLiveState (\l -> l{D.muted = On})

-- What the tool said back, all text blocks together.
said :: ToolResult -> Text
said r = T.concat [t | ContentText t <- r.toolResultContent]

-- A HEOS side that answers the search with these results.
searchReplying :: ByteString -> ByteString -> ByteString
searchReplying results = scripted [("browse/search", results)]

-- The recorded queue of 75 tracks: three Thievery Corporation albums
-- first, Nightmares on Wax last.
queued :: IO (ByteString -> ByteString)
queued = (\q -> scripted [("player/get_queue", q)]) <$> fixture "get_queue.json"

-- The device as the tracker leaves it while the queue's track n plays.
playingTrack :: Int -> Device -> IO Device
playingTrack n = withLiveState (\l -> l{D.nowPlaying = Just track})
 where
  track = H.Track{trackType = "song", song = "", station = Nothing, album = "", artist = "", imageUrl = "", albumId = "", mid = MediaId "", qid = QueueId n, sid = SourceId 10}

searching :: IO (ByteString -> ByteString)
searching = (\results -> scripted [("browse/search", results)]) <$> fixture "search_ok_computer.json"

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
spec = describe "Heos.Mcp" $ do
  describe "what the agent sees" $ do
    it "five tools, named in snake_case" $ do
      defs <- listed
      map (.toolDefinitionName) defs
        `shouldMatchList` ["heos_status", "heos_queue", "heos_play_music", "heos_search", "heos_transport", "heos_volume"]

    -- A tool without a description is a guess for the agent: the derive
    -- falls back to the constructor's name.
    it "every tool has a description of its own" $ do
      defs <- listed
      [d.toolDefinitionName | d <- defs, T.length d.toolDefinitionDescription < 20] `shouldBe` []

    it "every argument has a description" $ do
      defs <- listed
      let undescribed =
            [ (d.toolDefinitionName, arg)
            | d <- defs
            , Just (Object ps) <- [field "properties" (toJSON d.toolDefinitionInputSchema)]
            , (arg, p) <- KM.toList ps
            , field "description" p == Nothing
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

    it "only the query is required" $ do
      defs <- listed
      field "required" (schemaOf "heos_play_music" defs) `shouldBe` Just (toJSON ["query" :: Text])
      field "required" (schemaOf "heos_volume" defs) `shouldNotBe` Just (toJSON ["level" :: Text])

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

  describe "heos_status" $ do
    it "answers from the cache, without asking the device" $ do
      (result, cmds) <- withLive replyTo (call HeosStatus)
      said result `shouldBe` "Nothing is playing. Volume 15."
      cmds `shouldBe` []

    -- Found in the live test: muted, the status said nothing of it, and an
    -- agent asked "why is it quiet" would turn the volume up.
    it "says when the sound is muted" $ do
      (result, cmds) <- withLive replyTo (mutedDevice >=> call HeosStatus)
      said result `shouldBe` "Nothing is playing. Muted. Volume 15."
      cmds `shouldBe` []

  -- Asked for by the agent in the live test: after "added to the queue"
  -- it had no way to see the queue. The queue is not cached: each call
  -- asks the device.
  describe "heos_queue" $ do
    it "says which track plays, then the next ten, and how many more" $ do
      reply <- queued
      (result, cmds) <- withLive reply (playingTrack 2 >=> call HeosQueue)
      let lines' = T.lines (said result)
      take 2 lines'
        `shouldBe` [ "Track 2 of 75 is playing: Facing East by Thievery Corporation, from The Richest Man In Babylon."
                   , "3. The Outernationalist by Thievery Corporation, from The Richest Man In Babylon"
                   ]
      map (T.takeWhile (/= '.')) (drop 1 lines') `shouldBe` map (T.pack . show) [3 .. 12 :: Int] <> ["And 63 more"]
      sent cmds `shouldBe` [("player/get_queue", "pid=1")]

    it "near the end, lists what is left and no more" $ do
      reply <- queued
      (result, _) <- withLive reply (playingTrack 74 >=> call HeosQueue)
      T.lines (said result)
        `shouldBe` [ "Track 74 of 75 is playing: Rise (Reprise) by Nightmares on Wax, from Smokers Delight."
                   , "75. Gambia Via Vagator Beach by Nightmares on Wax, from Smokers Delight"
                   ]

    -- Nothing plays, or something outside the queue does (a radio
    -- station): the queue is listed from its start.
    it "with nothing from the queue playing, lists it from the start" $ do
      reply <- queued
      (result, _) <- withLive reply (call HeosQueue)
      let lines' = T.lines (said result)
      take 2 lines'
        `shouldBe` [ "75 tracks in the queue, none of them playing."
                   , "1. Heaven's Gonna Burn Your Eyes by Thievery Corporation, from The Richest Man In Babylon"
                   ]
      last lines' `shouldBe` "And 65 more."

    it "says when the queue is empty" $ do
      let empty = scripted [("player/get_queue", "{\"heos\": {\"command\": \"player/get_queue\", \"result\": \"success\", \"message\": \"pid=1\"}, \"payload\": []}\r\n")]
      (result, _) <- withLive empty (call HeosQueue)
      result.toolResultIsError `shouldBe` False
      said result `shouldBe` "The queue is empty."

  describe "heos_play_music" $ do
    it "searches, replaces the queue with the best match and says what plays" $ do
      reply <- searching
      (result, cmds) <- withLive reply (call (HeosPlayMusic "Ok Computer" Nothing Nothing))
      said result `shouldBe` "Playing ok computer by Sef, from lieve monsters"
      result.toolResultIsError `shouldBe` False
      map fst (sent cmds) `shouldBe` ["browse/search", "browse/add_to_queue"]
      snd (sent cmds !! 0) `shouldBe` "sid=10&search=Ok Computer&scid=3"
      snd (sent cmds !! 1) `shouldSatisfy` ("aid=4" `BS.isSuffixOf`)

    it "searches by the kind given" $ do
      reply <- searching
      (_, cmds) <- withLive reply (call (HeosPlayMusic "chill" (Just Playlist) Nothing))
      take 1 (sent cmds) `shouldBe` [("browse/search", "sid=10&search=chill&scid=6")]

    it "play_next puts the match after the current track" $ do
      reply <- searching
      (result, cmds) <- withLive reply (call (HeosPlayMusic "Ok Computer" Nothing (Just PlayNext)))
      said result `shouldSatisfy` ("Will play next: " `T.isPrefixOf`)
      snd (sent cmds !! 1) `shouldSatisfy` ("aid=2" `BS.isSuffixOf`)

    -- "Play Radiohead": the artist's own tracks container, not nothing.
    it "plays an artist as their tracks" $ do
      artists <- fixture "search_artist.json"
      (result, cmds) <- withLive (scripted [("browse/search", artists)]) (call (HeosPlayMusic "Radiohead" (Just Artist) Nothing))
      said result `shouldBe` "Playing Radiohead"
      sent cmds
        `shouldBe` [ ("browse/search", "sid=10&search=Radiohead&scid=1")
                   , ("browse/add_to_queue", "pid=1&sid=10&cid=LIBARTIST-Tracks-64518&aid=4")
                   ]

    -- Nothing played: an error, so the agent does not tell the user it did.
    it "nothing found is a tool error, and nothing is queued" $ do
      (result, cmds) <- withLive (scripted [("browse/search", emptySearch)]) (call (HeosPlayMusic "zzz" Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      said result `shouldSatisfy` ("Nothing found for \"zzz\"" `T.isPrefixOf`)
      map fst (sent cmds) `shouldBe` ["browse/search"]

    it "no source that can search is a tool error, and nothing is sent" $ do
      let noCriteria = withCatalogue (\c -> c{criteria = Map.empty})
      (result, cmds) <- withLive replyTo (noCriteria >=> call (HeosPlayMusic "x" Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      cmds `shouldBe` []

    -- The live failure, end to end: after a reconnect the catalogue had
    -- no Tidal and every search was refused at once. Once the catalogue is
    -- re-read the same device searches again, without a new connection.
    it "searches again once the catalogue gets its source back" $ do
      reply <- searching
      (results, cmds) <- withLive reply $ \d -> do
        full <- getSources d
        offline <- withCatalogue (\c -> c{sources = [s | s <- c.sources, s.sid /= SourceId 10]}) d >>= call (HeosSearch "Ok Computer" Nothing)
        online <- withCatalogue (\c -> c{sources = full}) d >>= call (HeosSearch "Ok Computer" Nothing)
        pure (offline, online)
      (fst results).toolResultIsError `shouldBe` True
      (snd results).toolResultIsError `shouldBe` False
      map fst (sent cmds) `shouldBe` ["browse/search"]

    it "a refusal comes back as a tool error in the device's words" $ do
      reply <- searching
      let refusing line
            | commandPath line == "browse/add_to_queue" = failReply "browse/add_to_queue" "eid=14&text=cannot play"
            | otherwise = reply line
      (result, _) <- withLive refusing (call (HeosPlayMusic "Ok Computer" Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      said result `shouldBe` "The player refused: cannot play."

  describe "heos_search" $ do
    it "lists at most ten matches, one per line, and plays nothing" $ do
      reply <- searching
      (result, cmds) <- withLive reply (call (HeosSearch "Ok Computer" Nothing))
      length (T.lines (said result)) `shouldBe` 10
      take 1 (T.lines (said result)) `shouldBe` ["ok computer by Sef, from lieve monsters"]
      map fst (sent cmds) `shouldBe` ["browse/search"]

    it "finds artists by name" $ do
      artists <- fixture "search_artist.json"
      (result, _) <- withLive (scripted [("browse/search", artists)]) (call (HeosSearch "Radiohead" (Just Artist)))
      T.lines (said result) `shouldBe` ["Radiohead", "Smashing Pumpkins", "Thom Yorke", "Portishead", "The Verve"]

    -- Unlike play_music, an empty search is an answer, not a failure.
    it "nothing found is an answer, not an error" $ do
      (result, _) <- withLive (scripted [("browse/search", emptySearch)]) (call (HeosSearch "zzz" Nothing))
      result.toolResultIsError `shouldBe` False

  describe "heos_transport" $ do
    it "next and previous are not mixed up" $ do
      (_, cmds) <- withLive replyTo (\d -> call (HeosTransport Next) d >> call (HeosTransport Previous) d)
      map fst (sent cmds) `shouldBe` ["player/play_next", "player/play_previous"]

    it "play resumes" $ do
      (result, cmds) <- withLive replyTo (call (HeosTransport Play))
      said result `shouldBe` "Playing."
      sent cmds `shouldBe` [("player/set_play_state", "pid=1&state=play")]

  -- The cached volume is 15.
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
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=10")]
      (_, louder) <- withLive replyTo (call (HeosVolume Nothing (Just 20) Nothing))
      sent louder `shouldBe` [("player/set_volume", "pid=1&level=35")]

    it "keeps within 0 and the ceiling" $ do
      (_, low) <- withLive replyTo (call (HeosVolume Nothing (Just (-50)) Nothing))
      (_, high) <- withLive replyTo (call (HeosVolume (Just 80) Nothing Nothing))
      map snd (sent low ++ sent high) `shouldBe` ["pid=1&level=0", "pid=1&level=40"]

    -- The agent asked for 80 and has to learn it got less, or it asks again.
    it "says so when the level stopped at the ceiling" $ do
      (result, _) <- withLive replyTo (call (HeosVolume (Just 80) Nothing Nothing))
      said result `shouldBe` "Volume 40, the ceiling."

    it "a delta stops at the ceiling too" $ do
      (result, cmds) <- withLive replyTo (call (HeosVolume Nothing (Just 30) Nothing))
      said result `shouldBe` "Volume 40, the ceiling."
      sent cmds `shouldBe` [("player/set_volume", "pid=1&level=40")]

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

  -- heos_play_music wakes the amplifier before it searches: the relays take
  -- some fifteen seconds, the search two of them, and so the search runs
  -- while the amplifier wakes. The play itself asks once more and finds it on.
  describe "heos_play_music wakes the amplifier before the search" $ do
    it "switches it on, then searches and plays" $ do
      amp <- statefulAmp Off
      found <- searchReplying <$> fixture "search_ok_computer.json"
      ((result, cmds), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) found (call (HeosPlayMusic "Ok Computer" Nothing Nothing))
      result.toolResultIsError `shouldBe` False
      lines' `shouldBe` ["PW?", "PWON", "PW?"]
      map commandPath cmds `shouldBe` ["browse/search", "browse/add_to_queue"]

    -- The price of waking first: when nothing is found, the amplifier is on
    -- for nothing. Fifteen seconds now against an amplifier left on.
    it "has switched it on even when the search finds nothing" $ do
      amp <- statefulAmp Off
      let nothing = searchReplying emptySearch
      ((result, _), lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) nothing (call (HeosPlayMusic "zzz" Nothing Nothing))
      result.toolResultIsError `shouldBe` True
      lines' `shouldBe` ["PW?", "PWON"]

    -- Music put in the queue does not play yet: no reason to wake anything.
    it "leaves it alone when the music only goes to the queue" $ do
      amp <- statefulAmp Off
      found <- searchReplying <$> fixture "search_ok_computer.json"
      (_, lines') <- withAmp (replyingWith amp) $ \conn ->
        withFakeDevice (Just conn) found (call (HeosPlayMusic "Ok Computer" Nothing (Just Append)))
      lines' `shouldBe` []

  describe "failures" $ do
    it "no device yet is a tool error that says to try again" $ do
      result <- handleTool mempty limits (throwIO Unavailable) anonymousContext HeosStatus
      result.toolResultIsError `shouldBe` True
      said result `shouldSatisfy` ("reconnecting" `T.isInfixOf`)

  -- One line per call: what the agent asked for, at Info when it went
  -- through, at Warn with the reason when it did not. The agent still gets
  -- its tool error; the log keeps the exception behind it.
  describe "log" $ do
    it "a call is logged at Info with the tool and its arguments" $ do
      (spy, logged) <- capturing
      _ <- withLive replyTo (\d -> handleTool spy limits (pure d) anonymousContext (HeosVolume (Just 30) Nothing Nothing))
      entries <- logged
      [msg | (Info, msg) <- entries, "MCP " `isPrefixOf` msg]
        `shouldSatisfy` any ("MCP HeosVolume {level = Just 30" `isPrefixOf`)

    -- getDevice runs inside the logged action: a call that never reached
    -- the device is in the log too.
    it "a call without a device is logged at Warn, and answered as a tool error" $ do
      (spy, logged) <- capturing
      result <- handleTool spy limits (throwIO Unavailable) anonymousContext HeosStatus
      result.toolResultIsError `shouldBe` True
      entries <- logged
      [msg | (Warn, msg) <- entries] `shouldSatisfy` any ("MCP HeosStatus has failed" `isPrefixOf`)
