-- |
-- Module      : Heos.Operations
-- Description : What a device can be asked to do
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The everyday actions on a connected device: playback, volume, search,
-- the queue and power. All of them address the player of the connection.
--
-- The getters without "ask" in the name answer from the state the
-- library keeps current, without a round trip to the device.
--
-- The actions throw 'Heos.Error.CommandError' when the device refuses or
-- does not answer, and 'Heos.Error.ConnectionError' when the connection
-- drops.
module Heos.Operations (
  -- * Playback
  play,
  playAll,
  pause,
  stop,
  next,
  prev,
  fadeOut,
  fadeOutBy,
  getPlayState,
  askPlayState,
  getNowPlaying,
  askNowPlaying,
  getPlayMode,
  setPlayMode,
  playStation,

  -- * Volume
  getVolume,
  askVolume,
  setVolume,
  volumeUp,
  volumeDown,
  getMute,
  setMute,
  toggleMute,

  -- * Search
  search,
  searchStations,

  -- * Queue
  showQueue,
  queueNext,
  queueLast,
  jumpToItem,
  queueRemoveAt,
  clearQueue,

  -- * Playlists
  saveQueueAsPlaylist,
  getPlaylists,
  deletePlaylist,

  -- * Power
  getPower,
  turnOn,
  turnOff,

  -- * Catalogue
  getPlayers,
  getSources,
) where

import Control.Exception qualified as Ex
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Reader (ask, asks, liftIO)
import Data.List (unsnoc)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Heos.App (runApp)
import Heos.Command.Avr (AvrCommand (..))
import Heos.Command.Heos (Command (..), Page (..), Range (..))
import Heos.Connection.Avr (sendAvrCommand)
import Heos.Connection.Heos (getPlayerId, sendCommand, subscribe)
import Heos.Device.State (searchable)
import Heos.Device.Types (Catalogue (..), DeviceEnv (..), DeviceM, DeviceState (..), LiveState (..), onAvr, onHeos)
import Heos.Envelope.Heos (HeosEvent (..), eventPid)
import Heos.Error (AvrError (..), CommandError (..), ConnectionError (Unavailable))
import Heos.Logger (HasLogger (loggerOf), Logger (logAt), Severity (..))
import Heos.Time (toMicros)
import Heos.Types
import Heos.Url (lookupParam)
import UnliftIO.Async (asyncWithUnmask, waitCatch)
import UnliftIO.Concurrent (threadDelay, withMVar)
import UnliftIO.Exception (catch, catchAny, throwIO)
import UnliftIO.IORef (IORef, newIORef, readIORef, writeIORef)
import UnliftIO.STM (atomically, readTChan, readTVarIO)
import UnliftIO.Timeout (timeout)

-- | Every player the device knows of.
getPlayers :: DeviceM [Player]
getPlayers = readState (.catalogue.players)

-- | Every music source of the device.
getSources :: DeviceM [MusicSource]
getSources = readState (.catalogue.sources)

-- | The track that is playing; 'Nothing' when the player is idle.
getNowPlaying :: DeviceM (Maybe Track)
getNowPlaying = readState (.live.nowPlaying)

-- | The track that is playing, asked from the device itself. Use it
--   right after starting playback, when 'getNowPlaying' may still show
--   the previous track.
askNowPlaying :: DeviceM (Maybe Track)
askNowPlaying = forPlayer GetNowPlayingMedia

-- | Whether the player plays, is paused or is stopped.
getPlayState :: DeviceM PlayState
getPlayState = readState (.live.playState)

-- | The same, asked from the device itself.
askPlayState :: DeviceM PlayState
askPlayState = forPlayer GetPlayState

-- | Whether the queue repeats, and whether it plays in random order
--   ('On' is random).
--
-- > (RepeatAll, Off)  -- the whole queue over and over, in its own order
getPlayMode :: DeviceM (RepeatMode, OnOff)
getPlayMode = readState (\s -> (s.live.repeatMode, s.live.shuffle))

-- | Set both at once: how the queue repeats, and whether it plays in
--   random order. To change only one, read the other with
--   'getPlayMode' first and pass it back.
--
-- > setPlayMode RepeatOff On  -- once through, in random order
setPlayMode :: RepeatMode -> OnOff -> DeviceM ()
setPlayMode mode shuffle = voidForPlayer $ \pid -> SetPlayMode pid mode shuffle

-- | Resume playback, and wait until the music plays. 'False' when it has
--   not started in 25 seconds. Switches the receiver on first if it is off.
play :: DeviceM Bool
play = do
  state <- getPlayState
  -- A device that plays already sends no event about it.
  if state == Play then True <$ resume else untilPlaying resume
 where
  resume = ensureOn >> setPlayState Play

-- | Replace the queue with these items, start the first, and wait until
--   the music plays. 'False' when it has not started in 25 seconds, or
--   when the list is empty. Switches the receiver on first if it is off.
--
-- > started <- playAll [album.target]
playAll :: [Playable] -> DeviceM Bool
playAll [] = pure False
playAll (item : items) = do
  ensureOn
  untilPlaying $ enqueue AddReplaceAndPlay item >> queueLast items

-- | Play a radio station by its id, the @mid@ of a 'Station' that
--   'searchStations' found, and wait until it sounds. 'False' when it has
--   not started in 25 seconds. Switches the receiver on first if it is off.
--
--   A station cannot be put in the queue: it only plays right away.
--
-- > started <- playStation (MediaId "s138946")  -- The Jazz Groove
playStation :: MediaId -> DeviceM Bool
playStation mid = do
  ensureOn
  untilPlaying . voidForPlayer $ \pid -> PlayStation pid tuneInSource Nothing mid

-- | Stop playback.
stop :: DeviceM ()
stop = setPlayState Stop

-- | Pause playback.
pause :: DeviceM ()
pause = setPlayState Pause

-- | Skip to the next track in the queue.
next :: DeviceM ()
next = voidForPlayer PlayNext

-- | Go back to the previous track in the queue.
prev :: DeviceM ()
prev = voidForPlayer PlayPrevious

-- | Fade the music out over this time, stop it, and put the volume back
--   to what it was. Does nothing when no music plays.
--
--   Someone who turns the volume down meanwhile is not overruled: the fade
--   goes on from there, and that is the volume put back. A cancelled fade
--   puts the volume back too. A failed one leaves it low: the music still
--   plays, and must not come back loud. When the computer was asleep half
--   way, the music is left alone.
--
--   To put the volume back it needs the connection: cancel the fade first,
--   and leave 'Heos.Device.Supervisor.withSupervised' after that.
--
-- > fadeOut 30  -- seconds
fadeOut :: NominalDiffTime -> DeviceM ()
fadeOut duration = do
  device <- ask
  player <- onHeos getPlayerId
  now <- liftIO getCurrentTime
  void . liftIO $ fadeWhile isBusy (loggerOf device.heos) (pure device) player (addUTCTime (2 * duration + 60) now) duration

-- | 'fadeOut' for a sleep timer: nobody is awake to ask again, so it goes
--   on after a dropped connection, from where it was. Takes the logger, how
--   to get the connected device, whose music to stop, until when it may
--   still be stopped, and how long the fade takes.
--
--   Another player that turns up after a reconnect is left alone. 'False'
--   when it got too late: then the music and the volume stay as they are.
--
-- > withSupervised params $ \getDevice -> do
-- >   player <- getDevice >>= \device -> runApp device (onHeos getPlayerId)
-- >   now <- getCurrentTime
-- >   fadeOutBy logger getDevice player (addUTCTime 3600 now) 30
fadeOutBy :: Logger -> IO DeviceEnv -> PlayerId -> UTCTime -> NominalDiffTime -> IO Bool
fadeOutBy = fadeWhile $ \e -> isBusy e || Ex.fromException e == Just NoReply || isJust (Ex.fromException @ConnectionError e)

-- What a fade remembers: enough to go on after a dropped connection.
data Fading = Fading
  { back :: Int -- the volume to put back at the end
  , level :: Int -- the volume the fade has brought it down to
  , stopped :: Bool -- the music is off, only the volume is left to do
  }

-- "Processing previous command": this passes by itself.
isBusy :: Ex.SomeException -> Bool
isBusy e = case Ex.fromException e of
  Just (Refused (Just 13) _) -> True
  _ -> False

-- The fade behind both. The first argument says which failures are worth
-- another try, a second later; any other ends the fade.
fadeWhile :: (Ex.SomeException -> Bool) -> Logger -> IO DeviceEnv -> PlayerId -> UTCTime -> NominalDiffTime -> IO Bool
fadeWhile passing logger getDevice player deadline duration = do
  memory <- newIORef Nothing
  let onPlayer :: DeviceM a -> IO a
      onPlayer act = do
        device <- getDevice
        runApp device $ do
          found <- onHeos getPlayerId
          when (found /= player) $ throwIO Unavailable
          act
      fade = onPlayer $ fadeDown memory deadline duration <* putVolumeBack memory
      undo = do
        now <- getCurrentTime
        again isBusy Debug (addUTCTime 15 now) (onPlayer (putVolumeBack memory))
  again passing Warn deadline fade `ifCancelled` undo
 where
  again :: (Ex.SomeException -> Bool) -> Severity -> UTCTime -> IO a -> IO a
  again worth severity end act =
    act `catchAny` \e -> do
      now <- getCurrentTime
      when (now > end || not (worth e)) $ throwIO e
      logger.logAt severity $ "Fading out: " <> Ex.displayException e <> ". Trying again."
      threadDelay 1_000_000
      again worth Debug end act

  -- The cleanup runs in a thread of its own: the one that was cancelled may
  -- be cancelled once more, and that must not leave the volume low. What
  -- goes wrong there is not told: the caller must hear "cancelled".
  ifCancelled :: IO a -> IO () -> IO a
  ifCancelled act cleanup =
    act `Ex.catch` \(e :: Ex.SomeAsyncException) -> do
      thread <- asyncWithUnmask $ \unmask -> unmask (timeout 20_000_000 cleanup)
      _ <- Ex.uninterruptibleMask_ (waitCatch thread)
      Ex.throwIO e

-- Brings the volume down to silence step by step, and stops the music.
-- 'False' when it got too late for that.
fadeDown :: IORef (Maybe Fading) -> UTCTime -> NominalDiffTime -> DeviceM Bool
fadeDown memory deadline duration = do
  state <- askPlayState
  volume <- askVolume
  readIORef memory >>= \case
    Nothing | state /= Play -> pure True
    before -> go $ if state == Play then found else found{level = volume, stopped = True}
     where
      found = maybe (Fading volume volume False) (noticing volume) before
      wait' = toMicros duration `div` max 1 volume
      go fading =
        liftIO getCurrentTime >>= \case
          now
            | now > deadline -> False <$ writeIORef memory Nothing
            | fading.stopped -> True <$ remember fading
            | fading.level <= 0 -> do
                remember fading
                stop
                remember fading{stopped = True}
                True <$ untilSilent (30 :: Int)
            | otherwise -> do
                let lower = fading{level = fading.level - 1}
                -- Remembered before it is sent: the reply may get lost.
                remember lower
                setVolume lower.level
                threadDelay wait'
                askVolume >>= go . (`noticing` lower)
 where
  remember = writeIORef memory . Just

  -- The device says "stopped" at once and plays on for 0.4 s (measured).
  -- Asks every 0.1 s until it is over, so that the volume does not come
  -- back into it. Takes how many times to ask at most.
  untilSilent tries = do
    state <- askPlayState
    when (state == Play && tries > 0) $ threadDelay 100_000 >> untilSilent (tries - 1)

-- Puts the volume back to where the fade has found it, if it is lower now.
-- Not when somebody has turned it up after the music stopped: they are
-- listening again, at 5, and 15 out of the blue would be loud.
putVolumeBack :: IORef (Maybe Fading) -> DeviceM ()
putVolumeBack memory =
  readIORef memory >>= \remembered -> forM_ remembered $ \fading -> do
    volume <- askVolume
    let level' = (noticing volume fading).back
        turnedUp = fading.stopped && volume > fading.level
    when (volume < level' && not turnedUp) $ setVolume level'
    writeIORef memory Nothing

-- Compares the volume the device names with the one the fade has set. Much
-- lower means that somebody has turned it down: that is the volume to put
-- back then. Some devices round what they are given, so one or two below is
-- not yet a person, unless the fade has not set anything so far.
noticing :: Int -> Fading -> Fading
noticing volume fading
  | volume < fading.level - rounding = fading{back = min fading.back volume, level = volume}
  | otherwise = fading{level = min fading.level volume}
 where
  rounding = if fading.level == fading.back then 0 else 2

-- | The volume, from 0 to 100.
getVolume :: DeviceM Int
getVolume = readState (.live.volume)

-- | The volume, asked from the device itself. Use it right after
--   'setVolume', when 'getVolume' may still give the level from before.
askVolume :: DeviceM Int
askVolume = forPlayer GetVolume

-- | Whether the sound is muted.
getMute :: DeviceM OnOff
getMute = readState (.live.muted)

-- | Set the volume, from 0 to 100.
setVolume :: Int -> DeviceM ()
setVolume vol = voidForPlayer (`SetVolume` vol)

-- | Raise the volume by this step, from 1 to 10.
volumeUp :: Int -> DeviceM ()
volumeUp vol = voidForPlayer (`VolumeUp` vol)

-- | Lower the volume by this step, from 1 to 10.
volumeDown :: Int -> DeviceM ()
volumeDown vol = voidForPlayer (`VolumeDown` vol)

-- | Switch mute to the other position. The volume level is kept.
toggleMute :: DeviceM ()
toggleMute = voidForPlayer ToggleMute

-- | Mute with 'On', unmute with 'Off'. The volume level is kept.
setMute :: OnOff -> DeviceM ()
setMute state = voidForPlayer (`SetMute` state)

-- | Search by name for an artist, album, track or playlist, and return
--   what of the results can be played. Searches the first music service
--   that is signed in and can search this way; throws 'NowhereToSearch'
--   when there is none.
--
-- > albums <- search AlbumKind "Kind of Blue"
search :: SearchKind -> Text -> DeviceM [Found]
search kind query =
  readState (searchable kind . (.catalogue)) >>= \case
    [] -> throwIO NowhereToSearch
    (sid, scid) : _ -> mapMaybe (toFound sid) <$> call (Search sid query scid Nothing)

-- | Search TuneIn for radio stations by name or genre. Needs no account.
--   Play one with 'playStation'.
--
-- > stations <- searchStations "jazz"
searchStations :: Text -> DeviceM [Station]
searchStations txt = mapMaybe toStation <$> call (Search tuneInSource txt stationCriteria Nothing)

-- | The whole queue, asked from the device.
showQueue :: DeviceM [QueueItem]
showQueue = allPages (\range -> forPlayer (`GetQueue` range))

-- | Put these items right after the track that is playing, in the order
--   given.
queueNext :: [Playable] -> DeviceM ()
-- Each one lands right after the playing track and pushes the earlier ones
-- back, so the last is sent first.
queueNext items = forM_ (reverse items) (enqueue AddPlayNext)

-- | Put these items at the end of the queue, in the order given.
queueLast :: [Playable] -> DeviceM ()
queueLast items = forM_ items (enqueue AddToEnd)

-- | Empty the queue.
clearQueue :: DeviceM ()
clearQueue = voidForPlayer ClearQueue

-- | Play the track at this place in the queue, counted from 1.
jumpToItem :: Int -> DeviceM ()
jumpToItem qid = voidForPlayer (`PlayQueueItem` QueueId qid)

-- | Remove the tracks at these places in the queue, counted from 1.
--   The device renumbers the queue afterwards, so remove several in
--   one call.
--
-- > queueRemoveAt [6, 7]
queueRemoveAt :: [Int] -> DeviceM ()
queueRemoveAt qids = voidForPlayer (`RemoveFromQueue` (QueueId <$> qids))

-- | Save the current queue as a playlist with this name. 'getPlaylists'
--   lists it afterwards, with its id.
--
-- > saveQueueAsPlaylist "Evening"
saveQueueAsPlaylist :: Text -> DeviceM ()
saveQueueAsPlaylist name = voidForPlayer (`SaveQueue` name)

-- | The playlists saved on the device, asked from the device itself.
--   Play one with 'playAll'.
--
-- > playlists <- getPlaylists
-- > started <- playAll [p.target | p <- playlists, p.name == "Evening"]
getPlaylists :: DeviceM [Playlist]
getPlaylists = allPages (call . GetPlaylists)

-- | Delete a saved playlist, one of those 'getPlaylists' returns. This
--   cannot be undone.
deletePlaylist :: Playlist -> DeviceM ()
deletePlaylist = call . DeletePlaylist playlistSource . (.cid)

-- | Whether the receiver is on. Throws 'AvrUnavailable' when the
--   control line is not open, 'AvrDisabled' when the parameters leave it
--   out, and 'AvrLineDropped' when it drops before the answer.
getPower :: DeviceM OnOff
getPower = onAvr (sendAvrCommand GetPower) >>= maybe (throwIO AvrDisabled) pure

-- | Switch the receiver on. Throws the same as 'getPower'. After
--   'AvrLineDropped' the receiver may have switched all the same.
turnOn :: DeviceM ()
turnOn = setPower On

-- | Switch the receiver to standby. Throws the same as 'turnOn'.
turnOff :: DeviceM ()
turnOff = setPower Off

-- Internal ---------------------------------------------------------------

-- Sets the player to play, pause or stop.
setPlayState :: PlayState -> DeviceM ()
setPlayState ps = voidForPlayer (`SetPlayState` ps)

-- Switches the receiver on or to standby.
setPower :: OnOff -> DeviceM ()
setPower state = onAvr (sendAvrCommand (SetPower state)) >>= maybe (throwIO AvrDisabled) pure

-- Switches the receiver on if it is off. Never fails: without the control
-- line, or when it does not answer, nothing happens.
ensureOn :: DeviceM ()
ensureOn =
  (getPower >>= \pow -> when (pow == Off) turnOn) `catch` \(_ :: AvrError) -> pure ()

-- Adds one item to the queue, and waits until the device has taken it.
enqueue :: QueueMode -> Playable -> DeviceM ()
enqueue mode playable = do
  lock <- asks (.queueLock)
  withMVar lock $ \_ ->
    void . waitForEvent (\e -> e.name == "player_queue_changed") 3 . voidForPlayer $ \pid -> case playable of
      PlayTrack sid cid mid -> AddTrackToQueue pid sid cid mid mode
      PlayContainer sid cid -> AddContainerToQueue pid sid cid mode

-- Runs an action and tells whether the player started playing after it.
-- Waits up to 25 seconds. When it plays already no event comes: see 'play'.
untilPlaying :: DeviceM () -> DeviceM Bool
untilPlaying = waitForEvent startedPlaying 25
 where
  startedPlaying e = e.name == "player_state_changed" && lookupParam "state" e.params == Just "play"

-- Runs an action and waits for an event of this player that fits; False
-- when none came in the given time.
waitForEvent :: (HeosEvent -> Bool) -> NominalDiffTime -> DeviceM () -> DeviceM Bool
waitForEvent wanted waitingTime action = do
  events <- onHeos subscribe
  ownPid <- onHeos getPlayerId
  action
  isJust <$> timeout (toMicros waitingTime) (go events ownPid)
 where
  go chan ownPid =
    atomically (readTChan chan) >>= \event ->
      unless (Just ownPid == eventPid event && wanted event) (go chan ownPid)

-- Reads a part of the state the library keeps.
readState :: (DeviceState -> a) -> DeviceM a
readState pick = asks (.state) >>= fmap pick . readTVarIO

-- The whole of a list the device gives in parts. Takes how to ask for one
-- part. A queue of 250 tracks is asked for three times: with no range,
-- then 99 to 198, then 198 to 297.
--
-- Each part begins with the last item already read. When it is another one,
-- the list has changed meanwhile, or the device ignores ranges. Then all of
-- it is read again; the same answer twice is the list. One that keeps
-- changing is 'Unreadable': half a list must not pass for the whole, when
-- the next step is to delete the only playlist of that name.
--
-- Some devices do not say how long the list is. Then a list of 50 or more
-- may be longer, and is read until a part brings nothing new.
allPages :: (Eq a) => (Maybe Range -> DeviceM (Page a)) -> DeviceM [a]
allPages ask' = go (5 :: Int) Nothing
 where
  go tries before = do
    page <- ask' Nothing
    rest page.total page.items >>= \case
      Right items -> pure items
      Left amiss@(items, _, _)
        | Just amiss == before -> pure items
        | tries <= 1 -> throwIO (Unreadable "a list that keeps changing while it is read")
        | otherwise -> go (tries - 1) (Just amiss)

  -- Left when a part does not fit: what was read, and how long the list is
  -- by the earlier parts and by this one.
  rest total items = case unsnoc items of
    Just (_, latest) | maybe (have >= 50) (have <) total -> do
      part <- (Just <$> ask' (Just (Range (have - 1) (have + 98)))) `catch` refused
      case part of
        Just Page{items = first : new, total = total'}
          | first == latest && (isNothing total' || total' == total)
          , not (null new && isJust total) ->
              if null new then pure (Right items) else rest total (items <> new)
        _ -> pure (Left (items, total, (.total) <$> part))
    _ -> pure (Right items)
   where
    have = length items

  refused = \case
    Refused (Just 9) _ -> pure Nothing -- "Out of range"
    other -> throwIO other

-- Sends a HEOS command and waits for the reply.
call :: Command a -> DeviceM a
call = onHeos . sendCommand

-- Sends a command that takes the player's id first, filling the id in:
-- forPlayer GetVolume, forPlayer (`GetQueue` Nothing).
forPlayer :: (PlayerId -> Command a) -> DeviceM a
forPlayer cmd = onHeos getPlayerId >>= call . cmd

-- forPlayer, with the reply dropped.
voidForPlayer :: (PlayerId -> Command a) -> DeviceM ()
voidForPlayer = void . forPlayer
