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
  -- * Catalogue
  getPlayers,
  getSources,
  snapshot,

  -- * Playback
  getNowPlaying,
  getPlayState,
  setPlayState,
  getPlayMode,
  setPlayMode,
  play,
  playItem,
  playAll,
  pause,
  stop,
  next,
  prev,
  untilPlaying,
  askNowPlaying,

  -- * Volume
  getVolume,
  getMute,
  setVolume,
  volumeUp,
  volumeDown,
  toggleMute,
  setMute,

  -- * Search
  search,
  whereToSearch,
  searchable,

  -- * Queue
  enqueue,
  showQueue,
  clearQueue,
  queueRemoveAt,
  jumpToItem,

  -- * Power
  getPower,
  setPower,
  turnOn,
  turnOff,
  ensureOn,
) where

import Control.Monad (forM_, unless, void, when)
import Control.Monad.Reader (asks)
import Data.Map qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Heos.Command.Avr (AvrCommand (..))
import Heos.Command.Heos (Command (..))
import Heos.Connection.Avr (sendAvrCommand)
import Heos.Connection.Heos (getPlayerId, sendCommand, subscribe)
import Heos.Device.Types (Catalogue (..), DeviceEnv (..), DeviceM, DeviceState (..), LiveState (..), onAvr, onHeos)
import Heos.Envelope.Heos (HeosEvent (..), eventPid)
import Heos.Error (AvrError (..))
import Heos.Time (Seconds (..), toMicros)
import Heos.Types
import Heos.Url (lookupParam)
import UnliftIO.Concurrent (withMVar)
import UnliftIO.Exception (catch, throwIO)
import UnliftIO.STM (atomically, readTChan, readTVarIO)
import UnliftIO.Timeout (timeout)

-- | Every player the device knows of.
getPlayers :: DeviceM [Player]
getPlayers = readState (.catalogue.players)

-- | Every music source of the device.
getSources :: DeviceM [MusicSource]
getSources = readState (.catalogue.sources)

-- | What the device is doing now: track, volume, mute and play state
--   together.
snapshot :: DeviceM LiveState
snapshot = readState (.live)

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

-- | Set the player to play, pause or stop.
setPlayState :: PlayState -> DeviceM ()
setPlayState ps = voidForPlayer (`SetPlayState` ps)

-- | Whether the queue repeats, and whether it plays in random order
--   ('On' is random).
--
-- > (RepeatAll, Off)  -- the whole queue over and over, in its own order
getPlayMode :: DeviceM (RepeatMode, OnOff)
getPlayMode = do
  LiveState{repeatMode, shuffle} <- snapshot
  pure (repeatMode, shuffle)

-- | Set both at once: how the queue repeats, and whether it plays in
--   random order. To change only one, read the other with
--   'getPlayMode' first and pass it back.
--
-- > setPlayMode RepeatOff On  -- once through, in random order
setPlayMode :: RepeatMode -> OnOff -> DeviceM ()
setPlayMode mode shuffle = voidForPlayer $ \pid -> SetPlayMode pid mode shuffle

-- | Resume playback. Switches the receiver on first if it is off.
play :: DeviceM ()
play = ensureOn >> setPlayState Play

-- | Replace the queue with this item and start playing it. Switches
--   the receiver on first if it is off.
playItem :: Playable -> DeviceM ()
playItem pl = ensureOn >> enqueue AddReplaceAndPlay pl

-- | Replace the queue with these items and start playing the first.
playAll :: [Playable] -> DeviceM ()
playAll [] = pure ()
playAll (item : items) = playItem item >> forM_ items (enqueue AddToEnd)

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

-- | The volume, from 0 to 100.
getVolume :: DeviceM Int
getVolume = readState (.live.volume)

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

-- | Search a source for a text and return what of the results can be
--   played. Get the source and the criterion from 'whereToSearch'.
search :: SourceId -> SearchCriteriaId -> Text -> DeviceM [Found]
search sid scid query = do
  results <- call (Search sid query scid Nothing)
  pure . mapMaybe (toFound sid) $ results

-- | Where to search for this kind of item: the first source that is
--   available, signed in and can search this way, and the criterion to
--   pass to 'search'. 'Nothing' when no source can.
whereToSearch :: SearchKind -> DeviceM (Maybe (SourceId, SearchCriteriaId))
whereToSearch kind = readState (listToMaybe . searchable kind . (.catalogue))

-- | Add a track or a container to the queue, and wait until the
--   device has taken it.
enqueue :: QueueMode -> Playable -> DeviceM ()
enqueue mode playable = do
  lock <- asks (.queueLock)
  withMVar lock $ \_ ->
    void . waitForEvent (\e -> e.name == "player_queue_changed") (Seconds 3) . voidForPlayer $ \pid -> case playable of
      PlayTrack sid cid mid -> AddTrackToQueue pid sid cid mid mode
      PlayContainer sid cid -> AddContainerToQueue pid sid cid mode

-- | Run an action and tell whether the player started playing after
--   it. Waits up to 25 seconds.
--
-- > started <- untilPlaying (playItem album)
untilPlaying :: DeviceM () -> DeviceM Bool
untilPlaying = waitForEvent startedPlaying (Seconds 25)
 where
  startedPlaying e = e.name == "player_state_changed" && lookupParam "state" e.params == Just "play"

-- Runs an action and waits for an event of this player that fits; False
-- when none came in the given time.
waitForEvent :: (HeosEvent -> Bool) -> Seconds -> DeviceM () -> DeviceM Bool
waitForEvent wanted waitingTime action = do
  events <- onHeos subscribe
  ownPid <- onHeos getPlayerId
  action
  isJust <$> timeout (toMicros waitingTime) (go events ownPid)
 where
  go chan ownPid =
    atomically (readTChan chan) >>= \event ->
      unless (Just ownPid == eventPid event && wanted event) (go chan ownPid)

-- | The whole queue, asked from the device.
showQueue :: DeviceM [QueueItem]
showQueue = forPlayer (`GetQueue` Nothing)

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

-- | Whether the receiver is on. Throws 'AvrUnavailable' when the
--   control line is not open.
getPower :: DeviceM OnOff
getPower = onAvr (sendAvrCommand GetPower) >>= maybe (throwIO AvrUnavailable) pure

-- | Switch the receiver on or to standby. Throws 'AvrUnavailable' when
--   the control line is not open.
setPower :: OnOff -> DeviceM ()
setPower state = onAvr (sendAvrCommand (SetPower state)) >>= maybe (throwIO AvrUnavailable) pure

-- | Switch the receiver on.
turnOn :: DeviceM ()
turnOn = setPower On

-- | Switch the receiver to standby.
turnOff :: DeviceM ()
turnOff = setPower Off

-- | Switch the receiver on if it is off. Never fails: without the
--   control line, or when it does not answer, nothing happens.
ensureOn :: DeviceM ()
ensureOn = do
  hasLine <- asks (isJust . (.avr))
  when hasLine $
    (getPower >>= \pow -> when (pow == Off) turnOn) `catch` \(_ :: AvrError) -> pure ()

-- Reads a part of the state the library keeps.
readState :: (DeviceState -> a) -> DeviceM a
readState pick = asks (.state) >>= fmap pick . readTVarIO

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

-- | Every source where this kind of item can be searched now, with the
--   criterion to use on each. A source counts when it is available and
--   signed in.
searchable :: SearchKind -> Catalogue -> [(SourceId, SearchCriteriaId)]
searchable kind cat =
  [ (s.sid, scid)
  | s <- cat.sources
  , s.available
  , isJust s.serviceUsername
  , Just scid <- [Map.lookup s.sid cat.criteria >>= criterionFor kind]
  ]
