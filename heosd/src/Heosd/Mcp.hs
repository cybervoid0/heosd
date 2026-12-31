-- The fields name the tool arguments in the schema; the handler matches on
-- the constructors and never calls a selector.
{-# OPTIONS_GHC -Wno-partial-fields #-}

-- | The MCP tools: what an agent sees and what each call does.
--
-- Few tools, not the protocol one to one: an agent picks better from five
-- than from fifty. Arguments are flat. Replies are short plain text, since
-- the model pays tokens for every character. Failures come back as tool
-- errors in words the model can act on, not as exceptions.
--
-- Nothing here knows about HTTP or Template Haskell. The server (in app/)
-- turns 'HeosTool' into tool definitions with one derive line, passing
-- 'descriptions' and 'handleTool' with its device.
module Heosd.Mcp (
  HeosTool (..),
  HeosToolSettings (..),
  HeosdTimer (..),
  Kind (..),
  Mode (..),
  Transport (..),
  serverInfo,
  descriptions,
  handleTool,
  fadeOutBy,
  stopTimer,
  defaultMcpSettings,
  renderPlayable,
  decodePlayable,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (readMVar, threadDelay)
import Control.Concurrent.Async (Async)
import Control.Exception (Handler (..), catches, onException, throwIO)
import Control.Monad (forM_, mfilter, void, when)
import Control.Monad.Reader (ReaderT (runReaderT), liftIO)
import Data.Bool (bool)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Heos.App (runApp)
import Heos.Device (DeviceEnv, DeviceM)
import Heos.Error (AvrError (..), CommandError (..), ConnectionError (..))
import Heos.Logger (Logger (logAt), Severity (Debug, Warn), loggedInfo, timed)
import Heos.Operations
import Heos.Types qualified as H
import MCP.Server (ClientContext, Content (..), McpServerInfo (..), ToolResult, toolError, toolResult)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import UnliftIO (MVar, async, cancel, catch, displayException, handleAny, modifyMVar_, poll)

-- | One constructor per tool. The name becomes the tool's name in
--   snake_case (HeosPlayMusic is heos_play_music), the fields its
--   arguments; a Maybe field is optional.
data HeosTool
  = HeosStatus
  | HeosQueue {change :: Maybe QueueAction, numbers :: Maybe [Int]}
  | HeosPlayMusic {query :: Text, kind :: Maybe Kind, mode :: Maybe Mode}
  | HeosPlayRadio {stationId :: Text}
  | HeosPlayFound {ids :: [Text], mode :: Maybe Mode}
  | HeosSearch {query :: Text, kind :: Maybe Kind}
  | HeosSearchRadio {query :: Text}
  | HeosTransport {action :: Transport}
  | HeosVolume {level :: Maybe Int, delta :: Maybe Int, muted :: Maybe Bool}
  | HeosPower {power :: Power}
  | HeosSleep {minutes :: Int}
  | HeosPlayMode {repeat :: Maybe Repeat, shuffle :: Maybe H.OnOff}
  | HeosPlaylists {edit :: Maybe PlaylistEdit, name :: Maybe Text}
  deriving (Show, Eq)

-- The enumerations below reach the agent as lists of allowed strings, the
-- constructor names in snake_case: "artist", "play_next", "previous". That
-- is why they are not SearchKind and QueueMode, which would read
-- "artist_kind" and "add_replace_and_play".

-- | What the query names.
data Kind = Artist | Album | Track | Playlist deriving (Show, Eq)

-- | Where the found music goes.
data Mode = Replace | PlayNext | Append deriving (Show, Eq)

-- | What to do with the playback.
data Transport = Play | Pause | Next | Previous deriving (Show, Eq)

data Power = On | Off | Read deriving (Show, Eq)

data HeosdTimer = HeosdTimer {thread :: Async (), endsAt :: UTCTime}

data Repeat = All | One | NoRepeat deriving (Show, Eq)

data QueueAction = Jump | Remove | Clear deriving (Show, Eq) -- то, что видит агент
data QueueEdit = JumpTo Int | RemoveAt [Int] | ClearAll -- то, с чем работает код
queueEdit :: Maybe QueueAction -> Maybe [Int] -> Either Text (Maybe QueueEdit)
queueEdit mbAction mbNums = case (mbAction, fromMaybe [] mbNums) of
  (Nothing, _) -> Right Nothing
  (Just Clear, _) -> Right (Just ClearAll)
  (Just Jump, [n]) -> Right (Just (JumpTo n))
  (Just Jump, _) -> Left "jump takes exactly one number, such as [4]."
  (Just Remove, []) -> Left "Give numbers: the tracks' numbers as heos_queue shows them."
  (Just Remove, ns) -> Right (Just (RemoveAt ns))

data PlaylistEdit = Save | Delete deriving (Show, Eq)
data PlayListHandle = SavePl Text | DeletePl Text | ShowAllPl
playlistHandle :: Maybe PlaylistEdit -> Maybe Text -> Either Text PlayListHandle
playlistHandle pl name = case (pl, name) of
  (Just Save, Just n) -> Right (SavePl n)
  (Just Save, Nothing) -> Left "Specify a playlist name to save."
  (Just Delete, Just n) -> Right (DeletePl n)
  (Just Delete, Nothing) -> Left "Specify a playlist name to delete."
  (Nothing, _) -> Right ShowAllPl

data HeosToolSettings = HeosToolSettings
  { maxVolume :: Int
  , searchResAmount :: Int
  , timerEndsWithClient :: Bool
  -- ^ The client starts heosd and ends it, and a sleep timer goes with it.
  }

defaultMcpSettings :: HeosToolSettings
defaultMcpSettings =
  HeosToolSettings
    { maxVolume = 30
    , searchResAmount = 30
    , timerEndsWithClient = False
    }

-- | Who the server is, and how to use it, in a few lines the agent reads
--   once when it connects.
serverInfo :: McpServerInfo
serverInfo =
  McpServerInfo
    { serverName = "heosd"
    , serverVersion = "0.1.0"
    , serverInstructions =
        "Plays music at home on a HEOS device. To play something, call heos_play_music \
        \with what the user asked for. When the user wants to choose, or the best match was the wrong one, \
        \call heos_search, then heos_play_found with the ids of the lines chosen. For radio, call \
        \heos_search_radio, then heos_play_radio with the id of the station. The play tools wait until \
        \the music has really started, so their answer needs no checking. heos_status \
        \tells what is playing and how loud, heos_queue what comes next. Volume is 0 to 100: change it in small steps unless the \
        \user names a number."
    }

-- | What the agent reads in tools/list: one line per tool, keyed by the
--   constructor, and one per argument, keyed by the field. The list is
--   flat, so a field two tools share (query, kind) gets one description
--   that fits both.
descriptions :: [(String, String)]
descriptions =
  [ ("HeosStatus", "What is playing, whether it is paused or muted, and the volume. Also tells whether the queue or the track repeats, whether shuffle is on, and, if a sleep timer is set, how long is left. Answers at once.")
  , ("HeosQueue", "What comes next: the current track, whether it plays, is paused or stopped, its place in the queue, and up to 10 tracks after it. For when the user asks what is next or whether something was added. With change, edits the queue instead: jump to a track, remove some, or clear it all.")
  , ("HeosPlayMusic", "Find music and play it in one call; the best match is used. Prefer this to heos_search when the user just wants to hear something. With replace it answers only when the music has started, which takes up to 15 seconds if the device was off: \"Playing\" means it plays, no need to check heos_status. The answer says how long the sound took. \"Queued, but playback has not started\" means it did not start in 25 seconds: tell the user, do not repeat the call.")
  , ("HeosPlayFound", "Play exactly what heos_search listed, by the ids at the ends of its lines. Searches nothing. Several ids, such as two albums, play one after another in the order given. With replace it answers only when the music has started, the same as heos_play_music, and names the track that began.")
  , ("HeosSearch", "Only find music, without playing it: up to 30 matches, one per line. Each line ends with its id in brackets; give that id to heos_play_found to play that very match. For when the user wants to choose.")
  , ("HeosSearchRadio", "Find live radio stations by name or genre, without playing them: up to 30, one per line. Each line ends with the station's id in brackets; give that id to heos_play_radio. The best match usually comes first. For a name nobody has, the list may still hold stations that do not fit: check the name before playing.")
  , ("HeosPlayRadio", "Play one radio station, by its id from heos_search_radio. It plays right away in place of the current music; a station cannot be put in the queue. Answers only when the station sounds, about 7 seconds: \"Playing.\" means it plays, no need to check heos_status. After that heos_status tells the station and the song on air.")
  , ("HeosTransport", "Resume, pause, skip to the next track or go back to the previous one. play answers only when the music has started, which takes several seconds if the device was asleep: \"Playing.\" means it plays, no need to check heos_status.")
  , ("HeosVolume", "Set, change or mute the volume. With no arguments, tells the current level and whether it is muted.")
  , ("HeosPower", "Switch the device on or to standby, or tell which of the two it is. Not needed before playing: heos_play_music, heos_play_found and heos_transport play switch it on themselves. For when the user asks to turn it off or on, or whether it is on. Answers when the device has confirmed the change. After a switch the device is busy for about 15 seconds and takes no other power command: do not switch it again right away.")
  , ("HeosSleep", "Stop the music after some minutes: a sleep timer. When the time is up, the volume fades out over 30 seconds, the music stops, and the volume goes back to what it was. For when the user wants to fall asleep to music or asks to turn it off later. Answers at once, there is no need to wait. A new call replaces the timer set before; 0 cancels it. heos_status tells how long is left.")
  , ("HeosPlayMode", "Set repeat and shuffle for the queue. Give only what the user asked to change: what is left out stays as it is. Answers with both as they are now. With no arguments, changes nothing and tells the current mode.")
  , ("HeosPlaylists", "The playlists saved on the device itself, one per line, each with its id in brackets; give that id to heos_play_found to play it. With no arguments, only lists them. With edit, saves the current queue as a playlist or deletes one. A deleted playlist cannot be brought back: delete only when the user asked for exactly that. Playlists of the music service are not here: find those with heos_search.")
  , ("query", "What to look for, in the user's words: an artist, album, song or playlist name; for radio, a station name or a genre such as jazz")
  , ("ids", "Ids from heos_search or heos_playlists: the text inside the last brackets of a line, without the brackets, such as 10:LIBALBUM-58990510. In the order they should play")
  , ("stationId", "The station's id: the text inside the last brackets of a line from heos_search_radio, without the brackets, such as s138946")
  , ("kind", "What the query names. Default: track. With artist, playing means their most popular tracks")
  , ("mode", "replace clears the queue and plays at once (default); play_next plays after the current track; append adds to the end of the queue")
  , ("change", "jump plays the track with that number; remove takes it out of the queue; clear empties the queue. Leave out to just see the queue")
  , ("numbers", "Track numbers as heos_queue shows them. jump takes one, such as [4]. remove takes one or several: give them all in one call, such as [6, 7], because after a remove the numbers shift")
  , ("action", "play resumes, pause pauses, next skips forward, previous goes back")
  , ("level", "Exact volume, 0 to 100. Wins over delta")
  , ("delta", "Change from the current volume: -5 is a bit quieter, 5 a bit louder")
  , ("muted", "true silences the sound, false brings it back; the level is kept")
  , ("power", "on switches the device on; off puts it to standby, which stops the music; read changes nothing and tells whether it is on")
  , ("minutes", "in how many minutes the music starts to fade out, such as 30; 0 cancels the timer")
  , ("repeat", "all repeats the whole queue, one repeats the current track, no_repeat plays the queue once")
  , ("shuffle", "on plays the queue in random order, off in its own order")
  , ("edit", "save makes a playlist of the whole current queue; delete removes a saved playlist for good. Both need name. Leave out to just see the playlists")
  , ("name", "The playlist's name. For save, what to call it; for delete, exactly as heos_playlists shows it, without the id. Not needed to see the list")
  ]

-- | Run one tool call. The device is asked for on every call: between two
--   calls the link may have dropped and come back as a new device.
handleTool :: Logger -> HeosToolSettings -> IO DeviceEnv -> MVar (Maybe HeosdTimer) -> ClientContext -> HeosTool -> IO ToolResult
handleTool logger settings getDevice timerVar _ tool = logging onDevice `catches` failures
 where
  HeosToolSettings{searchResAmount, maxVolume, timerEndsWithClient} = settings
  -- Единственный вход в DeviceM: устройство берётся заново на каждый вызов.
  onDevice = getDevice >>= \dev -> runApp dev (run tool)
  -- В лог попадает и неудача getDevice: устройства в этот момент ещё нет,
  -- поэтому окружением служит сам логгер.
  logging act = runReaderT (loggedInfo ("MCP " <> show tool) (liftIO act)) logger
  run :: HeosTool -> DeviceM ToolResult
  run = \case
    HeosStatus -> do
      nowPlaying <- getNowPlaying
      volume <- getVolume
      muted <- getMute
      playState <- getPlayState
      sleepNote <- liftIO $ readMVar timerVar >>= maybe (pure Nothing) timerNote
      repeatNote <- getPlayMode
      pure . done . T.unwords . catMaybes $
        [ Just (nowLine playState nowPlaying)
        , mutedNote muted
        , Just (volumeLine volume Nothing)
        , sleepNote
        , Just (uncurry playModeNote repeatNote)
        ]
    HeosQueue mbAction mbNum -> case queueEdit mbAction mbNum of
      Left errTxt -> pure . toolError $ errTxt
      Right Nothing -> do
        playing <- getNowPlaying
        playState <- getPlayState
        queue <- showQueue
        pure . done $ queueText playState ((.qid) <$> mfilter ((/= "station") . (.trackType)) playing) queue
      Right (Just (JumpTo n)) -> jumpToItem n >> pure (done ("Jumped to track " <> T.show n <> "."))
      Right (Just (RemoveAt ns)) -> queueRemoveAt ns >> pure (done ("Removed " <> T.show (length ns) <> " track(s) from queue."))
      Right (Just ClearAll) -> clearQueue >> pure (done "Queue is now empty.")
    HeosPlayMusic{query, kind, mode} ->
      search (searchKind kind) query >>= \case
        [] -> pure . toolError $ nothingFound query
        best : _ -> done <$> start (fromMaybe Replace mode) [best.target] (pure (describe best))
    HeosPlayRadio{stationId} -> done . bool "Sent, but the station has not started." "Playing." <$> playStation (H.MediaId stationId)
    HeosPlayFound{ids, mode} ->
      let placing = fromMaybe Replace mode
       in case traverse decodePlayable ids of
            Nothing -> pure $ toolError "One of the ids is not an id from heos_search. Nothing was queued."
            Just [] -> pure $ toolError "No ids given."
            Just ps -> do
              -- The ids name albums and tracks, not their titles. When the
              -- music starts now, the track that began says what plays.
              let count = T.show (length ps) <> " item(s)"
                  -- The music plays already: not learning its name is no failure.
                  playing = askNowPlaying `catch` \(_ :: CommandError) -> pure Nothing
                  nowOr fallback = maybe fallback (\t -> trackLine t.song t.artist t.album) <$> playing
              done <$> start placing ps (if placing == Replace then nowOr count else pure count)
    HeosSearch{query, kind} ->
      search (searchKind kind) query >>= \case
        [] -> pure . done $ nothingFound query
        found -> pure . done . T.intercalate "\n" . map listed . take searchResAmount $ found
    HeosSearchRadio{query} ->
      searchStations query >>= \case
        [] -> pure . done $ "No radio stations found for \"" <> query <> "\". Try other words."
        found -> pure . done . T.intercalate "\n" . map stationNote . take searchResAmount $ found
    HeosTransport{action} ->
      done <$> case action of
        Play -> bool "Sent, but playback has not started." "Playing." <$> play
        Pause -> pause >> pure "Paused."
        Next -> next >> pure "Skipped to the next track."
        Previous -> prev >> pure "Back to the previous track."
    HeosVolume{level, delta, muted} -> do
      volume <- getVolume
      muteState <- getMute
      -- Computed here rather than sent as volume_up/volume_down: the device
      -- takes steps of 1 to 10 only, and an agent may well ask for 20.
      -- The ceiling is for the agent. The user may have turned the knob past
      -- it: "a bit louder" then changes nothing, and "a bit quieter" counts
      -- from where the volume is.
      let requested = level <|> (volume +) <$> delta
          ceiling' = if isJust level then maxVolume else max maxVolume volume
          target = clampVolume ceiling' <$> requested
      forM_ target setVolume
      -- After the level: "silence it at 20" should end up silent.
      forM_ muted (setMute . bool H.Off H.On)
      pure . done . T.unwords . catMaybes $
        [ muteLine <$> muted <|> mutedNote muteState
        , Just . volumeLine (fromMaybe volume target) $ requested
        ]
    HeosPower{power} ->
      done <$> case power of
        On -> turnOn >> pure "Turned power on."
        Off -> turnOff >> pure "Turned power off."
        Read -> getPower >>= \p -> pure $ "Device is " <> bool "in standby mode." "on." (p == H.On)
    HeosSleep{minutes} -> case compare minutes 0 of
      -- Informs the agent that the minutes value below 0 is illegal
      LT -> pure . toolError $ "Minutes cannot be negative: give a number such as 30, or 0 to cancel the timer."
      -- By providing 0 (minutes), the agent can cancel the currently running timer
      EQ -> do
        liftIO $ stopTimer timerVar
        pure . done $ "Sleep timer was disabled."
      -- By providing minutes > 0 the agent cancels the running timer and sets a new one
      GT -> do
        now <- liftIO getCurrentTime
        let endsAt = addUTCTime (fromIntegral (minutes * 60)) now
        modifyMVar_ timerVar $ \oldMb -> do
          -- shut down old timer
          forM_ oldMb (cancel . (.thread))
          -- run new thread
          thread <- liftIO . async $ handleAny logFailure (runThread endsAt)
          -- putting new timer to MVar
          pure $ Just HeosdTimer{thread, endsAt}
        pure . done $ "Music will fade out and stop in " <> T.show minutes <> " min. Call again with 0 to cancel." <> sessionNote
       where
        -- The user has to hear it now: once the app is closed, nobody can
        -- tell them that the music will play till morning.
        sessionNote = if timerEndsWithClient then " This works only while this app stays open: tell the user not to close it." else ""
        runThread endsAt = do
          waitUntil endsAt
          fadeOutBy logger getDevice (addUTCTime timerPatience endsAt) 30

        logFailure e = logger.logAt Warn $ "Sleep timer has failed with: " <> displayException e
    HeosPlayMode{repeat = newRepeat, shuffle = newShuffle} -> do
      (repeatMode, shuffle) <- getPlayMode
      let mode = maybe repeatMode toRepeatMode newRepeat
          order = fromMaybe shuffle newShuffle
      when (isJust newRepeat || isJust newShuffle) $ setPlayMode mode order
      pure . done $ playModeNote mode order
     where
      toRepeatMode = \case
        All -> H.RepeatAll
        One -> H.RepeatOne
        NoRepeat -> H.RepeatOff
    HeosPlaylists{edit, name} -> case playlistHandle edit name of
      Left err -> pure . toolError $ err
      Right ShowAllPl ->
        getPlaylists >>= \case
          [] -> pure . done $ "No playlists are saved on the device."
          pls -> pure . done . T.intercalate "\n" . map playlistNote $ pls
      Right (DeletePl n) -> do
        playlists <- getPlaylists
        case filter (\pl -> pl.name == n) playlists of
          [pl] -> deletePlaylist pl >> pure (done ("Playlist \"" <> n <> "\" was deleted."))
          [] -> pure . toolError $ "No playlist is named exactly \"" <> n <> "\". Nothing was deleted."
          _ -> pure . toolError $ "Several playlists are named \"" <> n <> "\". Nothing was deleted."
      Right (SavePl n) -> do
        queue <- showQueue
        playlists <- getPlaylists
        if
          | null queue -> pure . toolError $ "The queue is empty: there is nothing to save."
          | any (\pl -> pl.name == n) playlists -> pure . toolError $ "A playlist named \"" <> n <> "\" already exists. Choose another name, or delete it first if the user agrees."
          | otherwise -> saveQueueAsPlaylist n >> pure (done ("The queue is saved as \"" <> n <> "\"."))

-- | Wait until this moment by the clock on the wall. One long 'threadDelay'
--   would not do: on Linux it stands still while a laptop sleeps, and would
--   end that much later.
waitUntil :: UTCTime -> IO ()
waitUntil moment = do
  left <- (moment `diffUTCTime`) <$> getCurrentTime
  when (left > 0) $ threadDelay (ceiling (1_000_000 * min 10 left)) >> waitUntil moment

-- | How late a sleep timer may still stop the music. Past that the user is
--   not falling asleep any more: a laptop that was shut at 23:00 and opened
--   the next evening must not silence a party.
timerPatience :: NominalDiffTime
timerPatience = 60 * 60

-- | A fade that broke off: the volume before it, and the one it had reached.
data BrokenFade = BrokenFade {before :: Int, reached :: Int}

-- | Fade the music out over the given time and stop it. When there is no
--   connection at that moment, wait for the device to come back and then do
--   it: the user is asleep and will not ask again. Past the deadline it
--   gives up.
--
--   A link that drops half way leaves the volume low: the fade started at
--   25 and broke off at 8. Whatever happens next, the 25 is put back, by the
--   next attempt or when the timer is cancelled; unless the volume is no
--   longer 8. Then somebody has changed it, and nothing is touched.
fadeOutBy :: Logger -> IO DeviceEnv -> UTCTime -> NominalDiffTime -> IO ()
fadeOutBy logger getDevice deadline duration = do
  broken <- newIORef Nothing
  let go severity =
        step `catches` [Handler (again severity . displayException @ConnectionError), Handler (noReply severity)]
      -- A link that is gone but not noticed yet looks like this. Any other
      -- answer would be the same the next time.
      noReply severity = \case
        NoReply -> again severity (displayException NoReply)
        other -> throwIO other
      again severity why = do
        logger.logAt severity $ "Sleep timer: " <> why <> ". Trying until the device is back."
        threadDelay 1_000_000
        go Debug

      -- Too late is checked on both sides: the device may never come, or be
      -- long in coming.
      step = unlessTooLate $ getDevice >>= \dev -> unlessTooLate (readIORef broken >>= maybe (fade dev) (runApp dev . finish))
      unlessTooLate act = do
        late <- tooLate
        started <- isJust <$> readIORef broken
        if late && not started then logger.logAt Warn "Sleep timer: too late to stop the music, giving up." else act

      fade dev = do
        (state, volume) <- runApp dev ((,) <$> getPlayState <*> getVolume)
        when (state == H.Play) $
          runApp dev (fadeOut duration) `onException` do
            reached <- runApp dev getVolume
            -- Not one step quieter: there is nothing to put back, and the
            -- next attempt fades from the start.
            when (reached /= volume) $ writeIORef broken (Just (BrokenFade volume reached))

      finish fadeLeft = do
        untouched <- leftAlone fadeLeft <$> getVolume
        state <- getPlayState
        late <- liftIO tooLate
        if untouched
          then when (state == H.Play && not late) stop >> setVolume fadeLeft.before
          else liftIO $ logger.logAt Warn "Sleep timer: somebody has changed the volume, leaving the music alone."

      -- Cancelled, or refused by the device: one last try for the volume.
      putBack = readIORef broken >>= mapM_ (\fadeLeft -> getDevice >>= \dev -> runApp dev (putVolumeBack fadeLeft))
      putVolumeBack fadeLeft = getVolume >>= \now -> when (leftAlone fadeLeft now) (setVolume fadeLeft.before)

  go Warn `onException` handleAny (const (pure ())) (void (timeout 5_000_000 putBack))
 where
  tooLate = (> deadline) <$> getCurrentTime
  -- The last command may have been carried out without an answer: one step
  -- lower, or the volume already put back.
  leftAlone BrokenFade{before, reached} now = now `elem` [reached, reached - 1, before]

-- | Stop the sleep timer, if one is set, and wait until it is over: caught
--   while the music fades, it first puts the volume back.
stopTimer :: MVar (Maybe HeosdTimer) -> IO ()
stopTimer timerVar = modifyMVar_ timerVar $ \timer -> Nothing <$ mapM_ (cancel . (.thread)) timer

-- | A line of the radio search, with the id heos_play_radio takes:
--   "The Jazz Groove [s138946]"
stationNote :: H.Station -> Text
stationNote H.Station{name, mid = H.MediaId stationId} = name <> " [" <> stationId <> "]"

playlistNote :: H.Playlist -> Text
playlistNote pl = pl.name <> " [" <> renderPlayable pl.target <> "]"

-- | What heos_status and heos_play_mode say about repeat and shuffle. Both
--   are always named: "Repeating the queue. Shuffle off."
playModeNote :: H.RepeatMode -> H.OnOff -> Text
playModeNote mode shuffle = T.unwords [repeatPart, shufflePart]
 where
  shufflePart = case shuffle of
    H.On -> "Shuffle on."
    H.Off -> "Shuffle off."
  repeatPart = case mode of
    H.RepeatAll -> "Repeating the queue."
    H.RepeatOne -> "Repeating this track."
    H.RepeatOff -> "Repeat off."

-- | What heos_status says about the timer: "Sleep in 12 min.", or nothing
--   when it has already finished.
timerNote :: HeosdTimer -> IO (Maybe Text)
timerNote timer = do
  finished <- isJust <$> poll timer.thread
  now <- getCurrentTime
  let left = ceiling (diffUTCTime timer.endsAt now / 60) :: Int
  pure $ if finished then Nothing else Just (note left)
 where
  note left
    | left > 0 = "Sleep in " <> T.show left <> " min."
    | otherwise = "Sleep timer: fading out now."

-- | Put the found music where the mode says, in the order given, and say
--   what was done. `naming` names the music: "Mir by OTT", "2 item(s)".
--   It runs after the music is in place, so it may ask what began to play.
--   Replace also says how long the sound took to start, so the agent need
--   not time it: "Playing Mir by OTT. Sound after 14 s."
start :: Mode -> [H.Playable] -> DeviceM Text -> DeviceM Text
start mode ps naming = case mode of
  Replace -> do
    (playing, ms) <- timed (playAll ps)
    what <- naming
    let seconds = T.show (round (fromIntegral ms / 1000 :: Double) :: Int)
    pure $
      if playing
        then "Playing " <> what <> ". Sound after " <> seconds <> " s."
        else "Queued, but playback has not started after " <> seconds <> " s: " <> what <> "."
  PlayNext -> queueNext ps >> said "Will play next: "
  Append -> queueLast ps >> said "Added to the end of the queue: "
 where
  said verb = (\what -> verb <> what <> ".") <$> naming

-- | What to search for; a track when the agent did not say.
searchKind :: Maybe Kind -> H.SearchKind
searchKind kind = case fromMaybe Track kind of
  Artist -> H.ArtistKind
  Album -> H.AlbumKind
  Track -> H.TrackKind
  Playlist -> H.PlaylistKind

-- | Exceptions from the device, in words the agent can act on.
failures :: [Handler ToolResult]
failures =
  [ Handler $ \case
      Unavailable -> failed "The player is not reachable right now; heosd is reconnecting. Try again in a few seconds."
      ConnectionLost -> failed "The connection to the player dropped. Try again in a few seconds."
      other -> failed . T.pack $ "Lost the player: " <> displayException other
  , Handler $ \case
      NoReply -> failed "The player did not answer in time. It may be busy or still waking up; try again."
      Refused _ text -> failed $ "The player refused: " <> fromMaybe "no reason given" text <> "."
      Unreadable what -> failed $ "The player answered with something heosd could not read: " <> what
      NowhereToSearch -> failed "No signed-in music service on the player can search for that."
  , Handler $ \case
      AvrNoReply -> failed "The device did not answer over telnet. It may still be switching on or off, which takes about 15 seconds: wait and try again. If it keeps happening, it may be off the network."
      AvrUnavailable -> failed "heosd has no telnet line to the device right now, so nothing was sent. It keeps trying to open one: try again in 10 seconds. If that does not help, network control may be switched off in the device's settings."
      AvrDisabled -> failed "Power control is switched off in heosd's config (avr: false), so heosd cannot switch the device or tell whether it is on."
      AvrLineDropped -> failed "The telnet line dropped before the device answered. If this was a switch, it may have worked all the same: check with power read in a few seconds, and do not tell the user it failed before that."
  ]
 where
  failed = pure . toolError

-- Replies

done :: Text -> ToolResult
done text = toolResult [ContentText text]

nothingFound :: Text -> Text
nothingFound q = "Nothing found for \"" <> q <> "\". Try other words or another kind."

-- | "Song by Artist, from Album", leaving out what is missing, and the
--   album when it is the found thing itself.
describe :: H.Found -> Text
describe f = f.name <> foldMap (" by " <>) f.artist <> foldMap (", from " <>) (mfilter (/= f.name) f.album)

nowLine :: H.PlayState -> Maybe H.Track -> Text
nowLine _ Nothing = "Nothing is playing."
nowLine H.Stop _ = "Stopped."
nowLine state (Just t) = verb <> trackLine t.song t.artist t.album <> foldMap (", on " <>) (mfilter (`notElem` ["", t.song]) t.station) <> "."
 where
  verb = if state == H.Pause then "Paused: " else "Playing: "

-- | "Song by Artist, from Album". Radio stations leave artist and album
--   empty, and an empty part is left out.
trackLine :: Text -> Text -> Text -> Text
trackLine song artist album = song <> part " by " artist <> part ", from " album
 where
  part prefix text = if T.null text then "" else prefix <> text

-- | The queue from the track playing now on: its place, then what comes
--   next, numbered as the device numbers it. What was played is left out,
--   and so is everything past 'queueShown': a queue of whole albums runs
--   to hundreds of tracks, and the agent pays for every line.
queueText :: H.PlayState -> Maybe H.QueueId -> [H.QueueItem] -> Text
queueText _ _ [] = "The queue is empty."
queueText playState current items = T.intercalate "\n" (header : map numbered shown <> more)
 where
  total = length items
  (header, upcoming) = case break (\i -> Just i.qid == current) items of
    (_, now : rest) -> ("Track " <> number now <> " of " <> T.show total <> doing <> itemLine now <> ".", rest)
    _ -> (T.show total <> " tracks in the queue, none of them playing.", items)
  doing = case playState of
    H.Play -> " is playing: "
    H.Pause -> " is paused: "
    H.Stop -> " is stopped: "
  (shown, hidden) = splitAt queueShown upcoming
  more = ["And " <> T.show (length hidden) <> " more." | not (null hidden)]
  numbered i = number i <> ". " <> itemLine i
  number i = let H.QueueId n = i.qid in T.show n
  itemLine i = trackLine i.song i.artist i.album

queueShown :: Int
queueShown = 10

volumeLine :: Int -> Maybe Int -> Text
volumeLine actual requested = "Volume " <> T.pack (show actual) <> if fromMaybe actual requested > actual then ", the ceiling." else "."

muteLine :: Bool -> Text
muteLine = bool "Sound on." "Muted."

-- | Muted is worth saying unasked: the agent would otherwise turn the volume
--   up to explain the silence. Sound on is the usual, and goes unsaid.
mutedNote :: H.OnOff -> Maybe Text
mutedNote = \case
  H.On -> Just (muteLine True)
  H.Off -> Nothing

-- | Keeps the volume in range [0..limit]
-- > *Limit -> value -> output*
clampVolume :: Int -> Int -> Int
clampVolume = (max 0 .) . min

-- | Строка выдачи поиска: описание и идентификатор для heos_play_found.
--   "Kid A by Radiohead [10:LIBALBUM-67890]"
listed :: H.Found -> Text
listed f = describe f <> " [" <> renderPlayable f.target <> "]"

renderPlayable :: H.Playable -> Text
renderPlayable =
  T.intercalate ":" . \case
    H.PlayTrack (H.SourceId sid) (H.ContainerId cid) (H.MediaId mid) -> [T.show sid, cid, mid]
    H.PlayContainer (H.SourceId sid) (H.ContainerId cid) -> [T.show sid, cid]

decodePlayable :: Text -> Maybe H.Playable
decodePlayable t = case T.splitOn ":" t of
  parts | any T.null parts -> Nothing
  [s, c]
    | Just sid <- toMbInt s -> Just $ H.PlayContainer (H.SourceId sid) (H.ContainerId c)
  [s, c, m]
    | Just sid <- toMbInt s -> Just $ H.PlayTrack (H.SourceId sid) (H.ContainerId c) (H.MediaId m)
  _ -> Nothing
 where
  toMbInt = readMaybe . T.unpack
