-- | 'Heos.Device' over a fake device: the start-up sequence (what the daemon
--   asks once a connection is up, in what order, what it keeps of the
--   answers) and the tracker that keeps the live state current from the
--   events. The device is a pair of socket pairs answering from recorded
--   replies; nothing here is about sockets as such, that is ConnectionSpec.
module Heos.DeviceSpec (spec) where

import Control.Concurrent.Async (race, withAsync)
import Control.Concurrent.STM (TChan, TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (bracket)
import Control.Monad (void)
import Control.Retry (constantDelay)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List (elemIndex, isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Void (Void, absurd)
import Heos.App (runApp)
import Heos.Error (CommandError (..))
import Heos.FakeDevice (answeringWith, commandPath, commandQuery, complaints, connectedAs, dropSeq, eventLine, failReply, fixture, messageReply, numbered, scripted)
import Heos.Internal (Catalogue (..), DeviceState (..), HeosEnv, HeosEvent, HeosParams (..), HeosSockets (..), LiveState (..), searchable)
import Heos.Internal qualified as Device
import Heos.Internal qualified as Heos
import Heos.Logger (Severity (..), capturing)
import Heos.Types (
  Account (..),
  Credentials (..),
  MusicSource (..),
  Network (..),
  OnOff (..),
  PlayState (..),
  Player (..),
  PlayerId (..),
  RepeatMode (..),
  SearchCriteriaId (..),
  SearchCriterion (..),
  SearchKind (..),
  SourceId (..),
  Track (..),
 )
import Network.Socket (Family (AF_UNIX), Socket, SocketType (Stream), close, socketPair, tupleToHostAddress)
import Network.Socket.ByteString (sendAll)
import System.Timeout (timeout)
import Test.Hspec

params :: HeosParams
params = HeosParams{playerName = Nothing, commandTimeout = 1, heartbeatDelay = 3600, maxLineLength = 64 * 1024, port = 1255, retryPolicy = constantDelay 10000, account = Nothing, address = Nothing, logger = mempty}

-- The library's own names run inside the connection's monad. The tests
-- are plain IO and hold the connection itself, so here the same names
-- take it as an argument.
initialize :: HeosEnv -> IO DeviceState
initialize conn = runApp conn Device.initialize

subscribe :: HeosEnv -> IO (TChan HeosEvent)
subscribe conn = runApp conn Heos.subscribe

eventTracker :: TChan HeosEvent -> TVar DeviceState -> HeosEnv -> IO Void
eventTracker chan state conn = runApp conn (Device.eventTracker chan state)

-- The player the connection came up with; the fixtures are recorded from it.
thePid :: PlayerId
thePid = PlayerId (-1245882071)

-- Which lane a command arrived on.
data Lane = EventsLane | CommandsLane deriving (Show, Eq)

-- The recorded replies to every start-up query. The same criteria for every
-- source: the fixture is Tidal's, and the test only counts and keys them.
-- The sign-in is answered the way the specification says (4.1.3): the flag
-- and the name, not an echo of the request.
startUpReplies :: IO (ByteString -> ByteString)
startUpReplies = do
  player <- fixture "get_player_info.json"
  players <- fixture "get_players.json"
  sources <- fixture "get_music_sources.json"
  criteria <- fixture "search_criteria.json"
  nowPlaying <- fixture "now_playing.json"
  let answer line
        | commandPath line == "browse/get_search_criteria" = numbered line criteria
        | otherwise = others line
      others =
        scripted
          [ ("system/check_account", messageReply "system/check_account" "signed_out")
          , ("system/sign_in", messageReply "system/sign_in" "signed_in&un=listener@example.com")
          , ("player/get_player_info", player)
          , ("player/get_players", players)
          , ("browse/get_music_sources", sources)
          , ("player/get_now_playing_media", nowPlaying)
          , ("player/get_volume", messageReply "player/get_volume" "pid=-1245882071&level=15")
          , ("player/get_mute", messageReply "player/get_mute" "pid=-1245882071&state=off")
          , ("player/get_play_state", messageReply "player/get_play_state" "pid=-1245882071&state=play")
          , ("player/get_play_mode", messageReply "player/get_play_mode" "pid=-1245882071&repeat=on_all&shuffle=on")
          ]
  pure answer

-- A connection to a device answering with `reply` on both lanes. The test
-- gets the connection and the device's end of the events lane, to push
-- events through. Returns the action's result and the commands the device
-- saw, with their lanes, in order.
withFake :: (ByteString -> ByteString) -> (HeosEnv -> Socket -> IO a) -> IO (a, [(Lane, ByteString)])
withFake = withFakeWith params

-- 'withFake' with the connection parameters chosen by the test, for the
-- tests that need a short command timeout.
withFakeWith :: HeosParams -> (ByteString -> ByteString) -> (HeosEnv -> Socket -> IO a) -> IO (a, [(Lane, ByteString)])
withFakeWith params' reply act =
  withPair $ \(ourEvents, devEvents) ->
    withPair $ \(ourCommands, devCommands) -> do
      seen <- newTVarIO []
      withAsync (answer seen EventsLane devEvents) $ \_ ->
        withAsync (answer seen CommandsLane devCommands) $ \_ -> do
          let sockets = HeosSockets (tupleToHostAddress (127, 0, 0, 1)) ourEvents ourCommands
          result <- connectedAs thePid params' sockets $ \conn -> act conn devEvents
          commands <- reverse <$> readTVarIO seen
          pure (result, commands)
 where
  withPair = bracket (socketPair AF_UNIX Stream 0) (\(a, b) -> close a >> close b)
  answer :: TVar [(Lane, ByteString)] -> Lane -> Socket -> IO ()
  answer seen lane = answeringWith reply (\line -> atomically (modifyTVar' seen ((lane, line) :)))

withStartUp :: (ByteString -> ByteString) -> IO (DeviceState, [(Lane, ByteString)])
withStartUp reply = withFake reply (\conn _ -> initialize conn)

-- Parameters with an account to sign in with.
signedIn :: HeosParams
signedIn = HeosParams{playerName = Nothing, commandTimeout = 1, heartbeatDelay = 3600, maxLineLength = 64 * 1024, port = 1255, retryPolicy = constantDelay 10000, account = Just Credentials{login = "listener@example.com", password = "secret"}, address = Nothing, logger = mempty}

-- The tracker's state before any event: a known live state, and an empty
-- catalogue, so a re-read one is told apart from it.
initial :: DeviceState
initial = DeviceState{catalogue = catalogueWith [] [], live = LiveState{nowPlaying = Nothing, volume = 10, muted = Off, playState = Stop, repeatMode = RepeatOff, shuffle = Off}}

-- Wire format of an event that carries no message, the way the device
-- sends sources_changed.
bareEvent :: ByteString -> ByteString
bareEvent name = "{\"heos\": {\"command\": \"event/" <> name <> "\"}}\r\n"

-- Run the tracker over a connection to a device answering with `reply`,
-- push the events, and hand the state to the check. The tracker runs in
-- the background the way 'withDevice' runs it, under 'race': if it dies,
-- the test fails with its exception at once, instead of waiting out a
-- state that will never come.
withTracker :: (ByteString -> ByteString) -> [ByteString] -> (TVar DeviceState -> IO a) -> IO a
withTracker = withTrackerWith params

withTrackerWith :: HeosParams -> (ByteString -> ByteString) -> [ByteString] -> (TVar DeviceState -> IO a) -> IO a
withTrackerWith params' reply events check' = fst <$> withTrackerSeen params' reply events check'

-- 'withTrackerWith' that also returns the commands the device saw.
withTrackerSeen :: HeosParams -> (ByteString -> ByteString) -> [ByteString] -> (TVar DeviceState -> IO a) -> IO (a, [(Lane, ByteString)])
withTrackerSeen params' reply events check' =
  withFakeWith params' reply $ \conn devEvents -> do
    chan <- subscribe conn
    state <- newTVarIO initial
    race (eventTracker chan state conn) (mapM_ (sendAll devEvents) events >> check' state)
      >>= either absurd pure

-- Wait for the state to satisfy the predicate; a second is plenty, and a
-- state that never gets there fails the test instead of hanging it.
awaitState :: TVar DeviceState -> (LiveState -> Bool) -> IO LiveState
awaitState state p = (.live) <$> awaitDevice "live state" state (p . (.live))

-- The same for the catalogue; returns the whole state, to check that the
-- live part was left alone.
awaitCatalogue :: TVar DeviceState -> (Catalogue -> Bool) -> IO DeviceState
awaitCatalogue state p = awaitDevice "catalogue" state (p . (.catalogue))

awaitDevice :: String -> TVar DeviceState -> (DeviceState -> Bool) -> IO DeviceState
awaitDevice what state p =
  timeout 1000000 (atomically (readTVar state >>= \s -> check (p s) >> pure s))
    >>= maybe (fail ("the " <> what <> " did not change within a second")) pure

-- A catalogue made by hand: sources with the three things 'searchable'
-- looks at, and the criteria the device listed for each.
catalogueWith :: [MusicSource] -> [(SourceId, [SearchCriterion])] -> Catalogue
catalogueWith sources criteria = Catalogue{player = somePlayer, players = [], sources, criteria = Map.fromList criteria, account = Nothing}

-- 'searchable' does not look at the player; the catalogue just needs one.
somePlayer :: Player
somePlayer = Player{name = "Amp", pid = PlayerId 1, model = "Amp", version = "1", ip = Just "127.0.0.1", network = Wired, lineout = Nothing, serial = Nothing}

source :: Text -> Int -> Bool -> Maybe Text -> MusicSource
source name n available serviceUsername =
  MusicSource{name, imageUrl = "", sourceType = "music_service", sid = SourceId n, available, serviceUsername}

criterion :: Text -> Int -> SearchCriterion
criterion name n = SearchCriterion{name, scid = SearchCriteriaId n, wildcard = False, cid = Nothing, playable = Nothing}

trackAndAlbum :: [SearchCriterion]
trackAndAlbum = [criterion "Track" 3, criterion "Album" 2]

-- What the library said through its logger: something at exactly this
-- severity that mentions the text.
said :: Severity -> String -> [(Severity, String)] -> Bool
said sev text = any (\(s, msg) -> s == sev && text `isInfixOf` msg)

spec :: Spec
spec = do
  -- Stage 31's first step: where can this kind of search go at all. Three
  -- sieves, all from what the device said at start-up: the source is
  -- available, someone is signed in, and it lists a criterion of the kind.
  describe "searchable" $ do
    let tidal = source "Tidal" 10 True (Just "listener@example.com")

    it "lists a source that is available, signed in and searchable by the kind, with its number for the kind" $
      searchable TrackKind (catalogueWith [tidal] [(SourceId 10, trackAndAlbum)]) `shouldBe` [(SourceId 10, SearchCriteriaId 3)]

    it "leaves out a source that is not available" $
      searchable TrackKind (catalogueWith [source "Deezer" 5 False (Just "x")] [(SourceId 5, trackAndAlbum)]) `shouldBe` []

    it "leaves out a source nobody is signed in to" $
      searchable TrackKind (catalogueWith [source "Qobuz" 30 True Nothing] [(SourceId 30, trackAndAlbum)]) `shouldBe` []

    it "leaves out a source without a criterion of that kind" $
      searchable PlaylistKind (catalogueWith [tidal] [(SourceId 10, trackAndAlbum)]) `shouldBe` []

    it "leaves out a source the device listed no criteria for" $
      searchable TrackKind (catalogueWith [tidal] []) `shouldBe` []

    it "keeps the device's order when several qualify" $ do
      let qobuz = source "Qobuz" 30 True (Just "someone")
          both = [(SourceId 10, trackAndAlbum), (SourceId 30, trackAndAlbum)]
      map fst (searchable AlbumKind (catalogueWith [qobuz, tidal] both)) `shouldBe` [SourceId 30, SourceId 10]

    -- The numbers are each source's own: "Album" is 2 on one service and
    -- may be 7 on another, so the number travels with its source.
    it "gives each source the number that source listed" $ do
      let qobuz = source "Qobuz" 30 True (Just "someone")
          own = [(SourceId 10, trackAndAlbum), (SourceId 30, [criterion "Album" 7])]
      searchable AlbumKind (catalogueWith [tidal, qobuz] own)
        `shouldBe` [(SourceId 10, SearchCriteriaId 2), (SourceId 30, SearchCriteriaId 7)]

  describe "initialize" $ do
    -- The order the vendor prescribes: events off first, so the state
    -- queries aren't interleaved with notifications; events on last.
    -- Subscriptions go over the events socket, queries over the commands
    -- socket, and the events socket never carries a query.
    it "runs the start-up sequence in the prescribed order, each command on its lane" $ do
      reply <- startUpReplies
      (_, commands) <- withStartUp reply
      map (fmap commandPath) commands
        `shouldBe` [(EventsLane, "system/register_for_change_events"), (CommandsLane, "system/check_account"), (CommandsLane, "player/get_players"), (CommandsLane, "browse/get_music_sources")]
          <> replicate 11 (CommandsLane, "browse/get_search_criteria")
          <> [ (CommandsLane, "player/get_now_playing_media")
             , (CommandsLane, "player/get_volume")
             , (CommandsLane, "player/get_mute")
             , (CommandsLane, "player/get_play_state")
             , (CommandsLane, "player/get_play_mode")
             , (EventsLane, "system/register_for_change_events")
             ]
      let enables = [BC.takeWhile (/= '&') q | q <- map (commandQuery . snd) commands, "enable=" `BS.isPrefixOf` q]
      enables `shouldBe` ["enable=off", "enable=on"]

    -- The player queries go to the connection's player, not to a fixed one.
    it "asks about the connection's player" $ do
      reply <- startUpReplies
      (_, commands) <- withStartUp reply
      filter (BS.isPrefixOf "pid=-1245882071" . commandQuery . snd) commands `shouldSatisfy` (== 5) . length

    -- Source numbers are never hard-coded: the criteria are asked for every
    -- source the device lists, and kept under that source's sid.
    it "asks the criteria of every source and keys them by sid" $ do
      reply <- startUpReplies
      (DeviceState{catalogue}, commands) <- withStartUp reply
      let sids = map (.sid) catalogue.sources
      length sids `shouldBe` 11
      Map.keys catalogue.criteria `shouldBe` Map.keys (Map.fromList [(s, ()) | s <- sids])
      [dropSeq (commandQuery c) | (_, c) <- commands, commandPath c == "browse/get_search_criteria"]
        `shouldBe` ["sid=" <> BC.pack (show s) | SourceId s <- sids]
      map length (Map.elems catalogue.criteria) `shouldSatisfy` all (== 4)

    -- The first silence may be a device that is waking up. Stored as
    -- "cannot be searched", Tidal would be lost until the next reconnect.
    it "asks a source that did not answer in time once more" $ do
      reply <- startUpReplies
      let silentOnce line = if "get_search_criteria" `BS.isInfixOf` line && "SEQUENCE=4" `BS.isInfixOf` line then "" else reply line
      (DeviceState{catalogue}, commands) <- withFakeWith params{commandTimeout = 0.1} silentOnce (\conn _ -> initialize conn)
      length [() | (_, c) <- commands, commandPath c == "browse/get_search_criteria"] `shouldBe` 12
      map length (Map.elems catalogue.criteria) `shouldSatisfy` all (== 4)

    -- "Processing previous command" passes by itself as well: a second later
    -- the device tells.
    it "asks a source once more when the device is busy" $ do
      reply <- startUpReplies
      let busyOnce line = if "get_search_criteria" `BS.isInfixOf` line && "SEQUENCE=4" `BS.isSuffixOf` line then failReply "browse/get_search_criteria" "eid=13&text=Processing previous command" else reply line
      (DeviceState{catalogue}, commands) <- withStartUp busyOnce
      length [() | (_, c) <- commands, commandPath c == "browse/get_search_criteria"] `shouldBe` 12
      map length (Map.elems catalogue.criteria) `shouldSatisfy` all (== 4)

    -- One service whose servers are down must not cost the whole device.
    it "leaves a source that never answers without search, and starts all the same" $ do
      reply <- startUpReplies
      let silent line = if "get_search_criteria?sid=10&" `BS.isInfixOf` line then "" else reply line
      (DeviceState{catalogue}, _) <- withFakeWith params{commandTimeout = 0.1} silent (\conn _ -> initialize conn)
      Map.lookup (SourceId 10) (length <$> catalogue.criteria) `shouldBe` Just 0
      length (filter (== 4) (map length (Map.elems catalogue.criteria))) `shouldBe` 10

    it "keeps the players the device lists" $ do
      reply <- startUpReplies
      (DeviceState{catalogue}, _) <- withStartUp reply
      map (.pid) catalogue.players `shouldBe` [thePid]

    -- The player the connection works with, as the device describes it:
    -- its name and firmware are what a person recognises the device by.
    it "keeps the description of the connection's player" $ do
      reply <- startUpReplies
      (DeviceState{catalogue}, _) <- withStartUp reply
      catalogue.player.pid `shouldBe` thePid
      catalogue.player.name `shouldBe` "Marantz MODEL 60n"

    -- The live state starts from the replies; from here on the events keep
    -- it current.
    it "takes what plays, the volume, mute, the play state, repeat and shuffle from the replies" $ do
      reply <- startUpReplies
      let muted line
            | commandPath line == "player/get_mute" = messageReply "player/get_mute" "pid=-1245882071&state=on"
            | otherwise = reply line
      (DeviceState{live}, _) <- withStartUp muted
      live.volume `shouldBe` 15
      live.muted `shouldBe` On
      live.playState `shouldBe` Play
      live.repeatMode `shouldBe` RepeatAll
      live.shuffle `shouldBe` On
      fmap (.song) live.nowPlaying `shouldBe` Just "Lebanese Blonde"

    -- A start-up reply the daemon cannot make sense of is Unreadable:
    -- half a state is no state.
    it "fails with Unreadable when a reply has no payload" $ do
      reply <- startUpReplies
      let broken line
            | commandPath line == "browse/get_music_sources" = messageReply "browse/get_music_sources" ""
            | otherwise = reply line
      withStartUp broken `shouldThrow` (\case Unreadable _ -> True; _ -> False)

    -- Stage 33: the account comes from the parameters. The sign-in goes
    -- before the source list, because which sources are available and
    -- signed in depends on it, and the device echoes the account name
    -- back, which the catalogue keeps.
    it "signs in with the account from the parameters, before asking the sources" $ do
      reply <- startUpReplies
      (DeviceState{catalogue}, commands) <- withFakeWith signedIn reply (\conn _ -> initialize conn)
      let paths = map (fmap commandPath) commands
          at p = elemIndex (CommandsLane, p) paths
      at "system/sign_in" `shouldSatisfy` (\i -> isJust i && i < at "browse/get_music_sources")
      [dropSeq (commandQuery c) | (_, c) <- commands, commandPath c == "system/sign_in"]
        `shouldBe` ["un=listener@example.com&pw=secret"]
      catalogue.account `shouldBe` Just (Account "listener@example.com")

    -- The device remembers its account across connections, and a sign-in
    -- is a trip to the HEOS cloud: hundreds of milliseconds, and it fails
    -- when the cloud does. So the daemon asks the device first, and signs
    -- in only when it is signed out.
    it "does not sign in again when the device is already signed in" $ do
      reply <- startUpReplies
      let already line
            | commandPath line == "system/check_account" = messageReply "system/check_account" "signed_in&un=listener@example.com"
            | otherwise = reply line
      (DeviceState{catalogue}, commands) <- withFakeWith signedIn already (\conn _ -> initialize conn)
      map (commandPath . snd) commands `shouldNotContain` ["system/sign_in"]
      catalogue.account `shouldBe` Just (Account "listener@example.com")

    it "asks the device before signing in" $ do
      reply <- startUpReplies
      (_, commands) <- withFakeWith signedIn reply (\conn _ -> initialize conn)
      let paths = map (fmap commandPath) commands
          at p = elemIndex (CommandsLane, p) paths
      at "system/check_account" `shouldSatisfy` (\i -> isJust i && i < at "system/sign_in")

    -- With no account in the parameters there is nothing to sign in with,
    -- but the device may be signed in already: that account is kept.
    it "keeps the account the device is signed in to, even without one in the parameters" $ do
      reply <- startUpReplies
      let already line
            | commandPath line == "system/check_account" = messageReply "system/check_account" "signed_in&un=listener@example.com"
            | otherwise = reply line
      (DeviceState{catalogue}, commands) <- withStartUp already
      map (commandPath . snd) commands `shouldNotContain` ["system/sign_in"]
      catalogue.account `shouldBe` Just (Account "listener@example.com")

    it "skips the sign-in without an account" $ do
      reply <- startUpReplies
      (DeviceState{catalogue}, commands) <- withStartUp reply
      map (commandPath . snd) commands `shouldNotContain` ["system/sign_in"]
      catalogue.account `shouldBe` Nothing

    -- A refused sign-in is a wrong login or password, which no retry will
    -- fix: the daemon carries on without an account, so the connection
    -- comes up and the local sources still play. A reconnect loop here
    -- would never reach the caller.
    it "carries on without an account when the device refuses the sign-in" $ do
      reply <- startUpReplies
      let refusing line
            | commandPath line == "system/sign_in" = failReply "system/sign_in" "eid=10&text=User not found"
            | otherwise = reply line
      (DeviceState{catalogue}, commands) <- withFakeWith signedIn refusing (\conn _ -> initialize conn)
      catalogue.account `shouldBe` Nothing
      map (commandPath . snd) commands `shouldContain` ["browse/get_music_sources"]

    -- Stage 34: what the start-up tells the log. The messages are matched
    -- by what they must carry (what, why), not by their wording.
    it "says that it signed in" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      _ <- withFakeWith signedIn{logger = spy} reply (\conn _ -> initialize conn)
      seen >>= (`shouldSatisfy` said Info "Signed in")

    -- The login is somebody's email, and people paste logs into bug
    -- reports. Only Debug, which is off by default, may carry it.
    it "keeps the login out of the log at the default level" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      _ <- withFakeWith signedIn{logger = spy} reply (\conn _ -> initialize conn)
      entries <- seen
      [msg | (severity, msg) <- entries, severity /= Debug, "listener@example.com" `isInfixOf` msg] `shouldBe` []

    it "complains about a refused sign-in, with the device's reason" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let refusing line
            | commandPath line == "system/sign_in" = failReply "system/sign_in" "eid=10&text=User not found"
            | otherwise = reply line
      _ <- withFakeWith signedIn{logger = spy} refusing (\conn _ -> initialize conn)
      seen >>= (`shouldSatisfy` any ("User not found" `isInfixOf`)) . complaints

    -- The sign-in command carries the password on the wire. Whatever the
    -- daemon logs about it, at any level, the password stays out.
    it "keeps the password out of the log, signed in or refused" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let refusing line
            | commandPath line == "system/sign_in" = failReply "system/sign_in" "eid=10&text=User not found"
            | otherwise = reply line
      _ <- withFakeWith signedIn{logger = spy} reply (\conn _ -> initialize conn)
      _ <- withFakeWith signedIn{logger = spy} refusing (\conn _ -> initialize conn)
      entries <- seen
      entries `shouldSatisfy` not . null
      map snd entries `shouldSatisfy` not . any ("secret" `isInfixOf`)

    it "has nothing to complain about when the start-up goes well" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      _ <- withFakeWith params{logger = spy} reply (\conn _ -> initialize conn)
      _ <- withFakeWith signedIn{logger = spy} reply (\conn _ -> initialize conn)
      complaints <$> seen `shouldReturn` []

  -- Stage 30's check: "what plays" is answered from the cache, so the cache
  -- has to follow the device. The events carry volume and play state
  -- themselves; a change of track is only announced, and the tracker asks.
  describe "tracker" $ do
    it "takes the volume from player_volume_changed" $ do
      reply <- startUpReplies
      withTracker reply [eventLine "player_volume_changed" "pid=-1245882071&level=42&mute=off"] $ \state -> do
        live <- awaitState state ((== 42) . (.volume))
        live.playState `shouldBe` Stop

    -- Mute comes in the same event as the level, and is a state of its
    -- own: muted, the level stays what it was.
    it "takes mute from player_volume_changed, with the level" $ do
      reply <- startUpReplies
      withTracker reply [eventLine "player_volume_changed" "pid=-1245882071&level=42&mute=on"] $ \state -> do
        live <- awaitState state ((== On) . (.muted))
        live.volume `shouldBe` 42

    it "takes the play state from player_state_changed" $ do
      reply <- startUpReplies
      withTracker reply [eventLine "player_state_changed" "pid=-1245882071&state=pause"] $ \state -> do
        live <- awaitState state ((== Pause) . (.playState))
        live.volume `shouldBe` 10

    -- Repeat and shuffle are set together but announced apart: the device
    -- sends an event only for the one that changed, so each event must
    -- leave the other alone.
    it "takes repeat from repeat_mode_changed, and leaves shuffle alone" $ do
      reply <- startUpReplies
      let events =
            [ eventLine "shuffle_mode_changed" "pid=-1245882071&shuffle=on"
            , eventLine "repeat_mode_changed" "pid=-1245882071&repeat=on_one"
            ]
      withTracker reply events $ \state -> do
        live <- awaitState state ((== RepeatOne) . (.repeatMode))
        live.shuffle `shouldBe` On

    it "takes shuffle from shuffle_mode_changed, and leaves repeat alone" $ do
      reply <- startUpReplies
      let events =
            [ eventLine "repeat_mode_changed" "pid=-1245882071&repeat=on_all"
            , eventLine "shuffle_mode_changed" "pid=-1245882071&shuffle=on"
            ]
      withTracker reply events $ \state -> do
        live <- awaitState state ((== On) . (.shuffle))
        live.repeatMode `shouldBe` RepeatAll

    it "ignores repeat and shuffle of another player" $ do
      reply <- startUpReplies
      let events =
            [ eventLine "repeat_mode_changed" "pid=777&repeat=on_all"
            , eventLine "shuffle_mode_changed" "pid=777&shuffle=on"
            , eventLine "player_volume_changed" "pid=-1245882071&level=7&mute=off"
            ]
      withTracker reply events $ \state -> do
        live <- awaitState state ((== 7) . (.volume))
        live.repeatMode `shouldBe` RepeatOff
        live.shuffle `shouldBe` Off

    -- A house can have several HEOS players, and each event names the one
    -- it is about. The state is that of our player (pid -1245882071), so
    -- the volume of player 777 is not ours: it stays 10, and the next
    -- event of our own player is still taken.
    it "ignores the volume of another player" $ do
      reply <- startUpReplies
      let events =
            [ eventLine "player_volume_changed" "pid=777&level=99&mute=on"
            , eventLine "player_state_changed" "pid=-1245882071&state=pause"
            ]
      withTracker reply events $ \state -> do
        live <- awaitState state ((== Pause) . (.playState))
        live.volume `shouldBe` 10
        live.muted `shouldBe` Off

    it "ignores the play state of another player" $ do
      reply <- startUpReplies
      let events =
            [ eventLine "player_state_changed" "pid=777&state=play"
            , eventLine "player_volume_changed" "pid=-1245882071&level=7&mute=off"
            ]
      withTracker reply events $ \state -> do
        live <- awaitState state ((== 7) . (.volume))
        live.playState `shouldBe` Stop

    it "asks the device what plays on player_now_playing_changed" $ do
      reply <- startUpReplies
      ((), commands) <- withFake reply $ \conn devEvents -> do
        chan <- subscribe conn
        state <- newTVarIO initial
        withAsync (eventTracker chan state conn) $ \_ -> do
          sendAll devEvents (eventLine "player_now_playing_changed" "pid=-1245882071")
          live <- awaitState state ((/= Nothing) . (.nowPlaying))
          fmap (.song) live.nowPlaying `shouldBe` Just "Lebanese Blonde"
      map (fmap commandPath) commands `shouldBe` [(CommandsLane, "player/get_now_playing_media")]

    -- An event the tracker cannot read is not a reason to guess: the state
    -- keeps its value, and the tracker goes on with the next event.
    it "leaves the state alone on an event without a readable value, and carries on" $ do
      reply <- startUpReplies
      let events =
            [ eventLine "player_volume_changed" "pid=-1245882071&mute=off"
            , eventLine "player_state_changed" "pid=-1245882071&state=sideways"
            , eventLine "player_volume_changed" "pid=-1245882071&level=7&mute=off"
            ]
      withTracker reply events $ \state -> do
        live <- awaitState state ((== 7) . (.volume))
        live.playState `shouldBe` Stop

    -- What the live test missed: the play state did not move, and the log
    -- could not say whether the event had come. Each event the tracker acts
    -- on is logged at Debug; a value it cannot read at Warn.
    it "logs the events it acts on at Debug" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      withTrackerWith params{logger = spy} reply [eventLine "player_state_changed" "pid=-1245882071&state=pause"] $ \state ->
        void $ awaitState state ((== Pause) . (.playState))
      seen `shouldReturn` [(Debug, "Event player_state_changed pid=-1245882071&state=pause")]

    it "says at Warn which value it could not read" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let events =
            [ eventLine "player_state_changed" "pid=-1245882071&state=sideways"
            , eventLine "player_volume_changed" "pid=-1245882071&level=7&mute=off"
            ]
      withTrackerWith params{logger = spy} reply events $ \state ->
        void $ awaitState state ((== 7) . (.volume))
      entries <- seen
      [msg | (Warn, msg) <- entries] `shouldBe` ["Event without a readable state, the state is kept"]

    -- The progress event comes every second while music plays: logged, it
    -- would bury everything else at Debug.
    it "keeps the progress event out of the log" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let events =
            [ eventLine "player_now_playing_progress" "pid=-1245882071&cur_pos=1000&duration=399000"
            , eventLine "player_volume_changed" "pid=-1245882071&level=7&mute=off"
            ]
      withTrackerWith params{logger = spy} reply events $ \state ->
        void $ awaitState state ((== 7) . (.volume))
      entries <- seen
      map snd entries `shouldSatisfy` not . any ("progress" `isInfixOf`)

    -- A now-playing reply without payload is a bad reply, not a dead
    -- connection: the track stays as it was and the tracker survives.
    it "survives a now-playing reply it cannot decode" $ do
      reply <- startUpReplies
      let broken line
            | commandPath line == "player/get_now_playing_media" = messageReply "player/get_now_playing_media" "pid=-1245882071"
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTracker broken events $ \state -> do
        live <- awaitState state ((== 3) . (.volume))
        live.nowPlaying `shouldBe` Nothing

    -- The device refuses the query (result=fail). That is the device's
    -- answer, not a dead link: the tracker notes it and goes on. Today the
    -- Refused kills the tracker, the race cancels the user's action, and
    -- since CommandError is not one of the reconnect handlers' exceptions, the
    -- whole daemon dies over one refused command.
    it "survives a now-playing reply the device refuses" $ do
      reply <- startUpReplies
      let refusing line
            | commandPath line == "player/get_now_playing_media" = failReply "player/get_now_playing_media" "eid=12&text=System error"
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTracker refusing events $ \state -> do
        live <- awaitState state ((== 3) . (.volume))
        live.nowPlaying `shouldBe` Nothing

    -- "Processing previous command" passes by itself: a second later the
    -- device names the track.
    it "asks a busy device once more what plays" $ do
      reply <- startUpReplies
      let busyOnce line
            | commandPath line == "player/get_now_playing_media" && "SEQUENCE=0" `BS.isSuffixOf` line = failReply "player/get_now_playing_media" "eid=13&text=Processing previous command"
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      (track, commands) <- withTrackerSeen params busyOnce events $ \state ->
        timeout 3_000_000 (atomically (readTVar state >>= \s -> check (s.live.volume == 3) >> pure s.live.nowPlaying))
      length commands `shouldBe` 2
      fmap isJust track `shouldBe` Just True

    -- The device never answers the query. Whether the link is alive is the
    -- heartbeat's call, not the tracker's: it gives up on this track and
    -- goes on with the next event. Today the NoReply kills the
    -- tracker, and with it the connection.
    it "survives a now-playing query the device never answers" $ do
      reply <- startUpReplies
      let silent line
            | commandPath line == "player/get_now_playing_media" = "" -- nothing goes back
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTrackerWith params{commandTimeout = 0.1} silent events $ \state -> do
        live <- awaitState state ((== 3) . (.volume))
        live.nowPlaying `shouldBe` Nothing

    -- Stage 34: a track the tracker could not refresh leaves the old one
    -- in the state, so each failure above has to show up in the log, and
    -- nothing when all is well. How many lines a failure takes is not
    -- pinned: the connection reports the failed command, the tracker what
    -- it did about it.
    it "complains about a refused now-playing query, with the device's reason" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let refusing line
            | commandPath line == "player/get_now_playing_media" = failReply "player/get_now_playing_media" "eid=12&text=System error"
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTrackerWith params{logger = spy} refusing events $ \state -> do
        _ <- awaitState state ((== 3) . (.volume))
        seen >>= (`shouldSatisfy` any ("System error" `isInfixOf`)) . complaints

    -- A reply without a payload is not a failure: it decodes as "nothing
    -- plays", the state takes it, and there is nothing to report.
    it "does not complain about a now-playing reply without a track" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let idle line
            | commandPath line == "player/get_now_playing_media" = messageReply "player/get_now_playing_media" "pid=-1245882071"
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTrackerWith params{logger = spy} idle events $ \state -> do
        _ <- awaitState state ((== 3) . (.volume))
        complaints <$> seen `shouldReturn` []

    it "complains about a now-playing query the device never answers" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let mute line
            | commandPath line == "player/get_now_playing_media" = "" -- nothing goes back
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTrackerWith params{commandTimeout = 0.1, logger = spy} mute events $ \state -> do
        _ <- awaitState state ((== 3) . (.volume))
        seen >>= (`shouldSatisfy` (not . null)) . complaints

    it "complains about every failed query, not only the first" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let refusing line
            | commandPath line == "player/get_now_playing_media" = failReply "player/get_now_playing_media" "eid=12&text=System error"
            | otherwise = reply line
          events =
            [ eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTrackerWith params{logger = spy} refusing events $ \state -> do
        _ <- awaitState state ((== 3) . (.volume))
        seen >>= (`shouldSatisfy` (>= 3)) . length . complaints

    it "has nothing to complain about while the events are in order" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let events =
            [ eventLine "player_state_changed" "pid=-1245882071&state=pause"
            , eventLine "player_now_playing_changed" "pid=-1245882071"
            , eventLine "player_queue_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"
            ]
      withTrackerWith params{logger = spy} reply events $ \state -> do
        _ <- awaitState state ((== 3) . (.volume))
        complaints <$> seen `shouldReturn` []

    it "ignores events about other things" $ do
      reply <- startUpReplies
      let events =
            [ eventLine "player_queue_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=5&mute=off"
            ]
      withTracker reply events $ \state -> do
        live <- awaitState state ((== 5) . (.volume))
        live.playState `shouldBe` Stop

    -- Events the tracker does not act on still show up at Debug: when the
    -- device does something unexpected, the log says what it sent.
    it "logs the events it does not act on at Debug" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let events =
            [ eventLine "player_queue_changed" "pid=-1245882071"
            , eventLine "player_volume_changed" "pid=-1245882071&level=5&mute=off"
            ]
      withTrackerWith params{logger = spy} reply events $ \state ->
        void $ awaitState state ((== 5) . (.volume))
      seen >>= (`shouldSatisfy` said Debug "player_queue_changed")

  -- What broke live (2026-12-03): the device closed the link, and when it
  -- let the daemon back in, its online services were still starting. The
  -- source list had the five local sources only, the catalogue kept that
  -- list until the next reconnect, and every search was refused while
  -- Tidal was long back. The device says when its sources or its account
  -- change; the tracker re-reads the catalogue then.
  describe "tracker and the catalogue" $ do
    it "re-reads the catalogue on sources_changed" $ do
      reply <- startUpReplies
      (st, commands) <- withTrackerSeen params reply [bareEvent "sources_changed"] $ \state ->
        awaitCatalogue state ((== 11) . length . (.sources))
      searchable TrackKind st.catalogue `shouldBe` [(SourceId 10, SearchCriteriaId 3)]
      map (fmap commandPath) commands
        `shouldBe` [(CommandsLane, "system/check_account"), (CommandsLane, "player/get_players"), (CommandsLane, "browse/get_music_sources")]
          <> replicate 11 (CommandsLane, "browse/get_search_criteria")

    -- The catalogue is what the device is, the live state what it does:
    -- a new source list does not touch the volume or the play state.
    it "leaves the live state alone while re-reading the catalogue" $ do
      reply <- startUpReplies
      st <- withTracker reply [bareEvent "sources_changed"] $ \state ->
        awaitCatalogue state ((== 11) . length . (.sources))
      st.live.volume `shouldBe` 10
      st.live.playState `shouldBe` Stop

    it "re-reads the catalogue on user_changed, with the account" $ do
      reply <- startUpReplies
      let signedInNow line
            | commandPath line == "system/check_account" = messageReply "system/check_account" "signed_in&un=listener@example.com"
            | otherwise = reply line
      st <- withTracker signedInNow [eventLine "user_changed" "signed_in&un=listener@example.com"] $ \state ->
        awaitCatalogue state ((== Just (Account "listener@example.com")) . (.account))
      length st.catalogue.sources `shouldBe` 11

    -- The re-read goes the way the start-up does: a device that signed
    -- out is signed back in with the account from the parameters. The
    -- daemon is told to be signed in; it stays so.
    it "signs back in when the device says it signed out" $ do
      reply <- startUpReplies
      (st, commands) <- withTrackerSeen signedIn reply [eventLine "user_changed" "signed_out"] $ \state ->
        awaitCatalogue state (isJust . (.account))
      st.catalogue.account `shouldBe` Just (Account "listener@example.com")
      map (commandPath . snd) commands `shouldContain` ["system/sign_in"]

    -- A failed re-read is not a dead link. The device's refusal, or its
    -- silence, must not reach the reconnect loop: it does not retry a
    -- CommandError once connected, and the whole daemon would go down.
    -- The tracker keeps the catalogue it had and goes on.
    it "survives a catalogue re-read the device refuses, and keeps the old catalogue" $ do
      reply <- startUpReplies
      let refusing line
            | commandPath line == "browse/get_music_sources" = failReply "browse/get_music_sources" "eid=12&text=System error"
            | otherwise = reply line
          events = [bareEvent "sources_changed", eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"]
      withTracker refusing events $ \state -> do
        _ <- awaitState state ((== 3) . (.volume))
        st <- readTVarIO state
        st.catalogue.sources `shouldBe` []

    -- Read for the second time, and the device refuses at just the moment it
    -- is asked how to search. The first reading takes commands 0 to 13.
    it "still knows how to search when that cannot be read again" $ do
      reply <- startUpReplies
      let number = maybe 0 fst . BC.readInt . BS.drop 9 . snd . BS.breakSubstring "SEQUENCE="
          refusingLater line
            | commandPath line == "browse/get_search_criteria" && number line > 13 = failReply "browse/get_search_criteria" "eid=12&text=System error"
            | otherwise = reply line
          events = [bareEvent "sources_changed", bareEvent "sources_changed", eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"]
      (st, commands) <- withTrackerSeen params refusingLater events $ \state ->
        awaitState state ((== 3) . (.volume)) >> readTVarIO state
      length (filter ((== "browse/get_search_criteria") . commandPath . snd) commands) `shouldBe` 22
      searchable TrackKind st.catalogue `shouldBe` [(SourceId 10, SearchCriteriaId 3)]

    it "survives a catalogue re-read the device never answers" $ do
      reply <- startUpReplies
      let silent line
            | commandPath line == "browse/get_music_sources" = "" -- nothing goes back
            | otherwise = reply line
          events = [bareEvent "sources_changed", eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"]
      withTrackerWith params{commandTimeout = 0.1} silent events $ \state -> do
        _ <- awaitState state ((== 3) . (.volume))
        st <- readTVarIO state
        st.catalogue.sources `shouldBe` []

    -- The old catalogue may be the wrong one, as it was live: the log has
    -- to say that the re-read failed, and why.
    it "complains about a refused catalogue re-read, with the device's reason" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let refusing line
            | commandPath line == "browse/get_music_sources" = failReply "browse/get_music_sources" "eid=12&text=System error"
            | otherwise = reply line
          events = [bareEvent "sources_changed", eventLine "player_volume_changed" "pid=-1245882071&level=3&mute=off"]
      withTrackerWith params{logger = spy} refusing events $ \state ->
        void $ awaitState state ((== 3) . (.volume))
      seen >>= (`shouldSatisfy` any ("System error" `isInfixOf`)) . complaints

    -- Whether these events come at all is what the live test has to show:
    -- they are logged at Debug when they do.
    it "logs sources_changed and user_changed at Debug" $ do
      reply <- startUpReplies
      (spy, seen) <- capturing
      let events = [bareEvent "sources_changed", eventLine "user_changed" "signed_out"]
      withTrackerWith params{logger = spy} reply events $ \state ->
        void $ awaitCatalogue state ((== 11) . length . (.sources))
      entries <- seen
      entries `shouldSatisfy` said Debug "sources_changed"
      entries `shouldSatisfy` said Debug "user_changed"
