module Heos.Operations (
  -- * Catalogue
  getPlayers,
  getSources,
  snapshot,

  -- * Playback
  getNowPlaying,
  getPlayState,
  setPlayState,
  play,
  playItem,
  playAll,
  pause,
  stop,
  next,
  prev,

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

  -- * Power
  getPower,
  setPower,
  turnOn,
  turnOff,
  ensureOn,
) where

import Control.Concurrent.STM (atomically, readTChan, readTVarIO)
import Control.Exception (catch, throwIO)
import Control.Monad (forM_, unless, void, when)
import Data.Map qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Command.Avr (AvrCommand (..))
import Heos.Command.Heos (Command (..))
import Heos.Connection.Avr (sendAvrCommand)
import Heos.Connection.Heos (sendCommand, subscribe)
import Heos.Connection.Types (HeosConnection (..))
import Heos.Device (Catalogue (..), Device (..), DeviceState (..), LiveState (..))
import Heos.Envelope.Heos (HeosEvent (..))
import Heos.Error (AvrError (..))
import Heos.Time (Seconds (..), toMicros)
import Heos.Types
import Heos.Url (lookupParam)
import System.Timeout (timeout)
import Text.Read (readMaybe)

-- * Catalogue

-- | All players the device knows of, from the catalogue.
getPlayers :: Device -> IO [Player]
getPlayers = readState (.catalogue.players)

-- | All music sources, from the catalogue.
getSources :: Device -> IO [MusicSource]
getSources = readState (.catalogue.sources)

snapshot :: Device -> IO LiveState
snapshot = readState (.live)

-- * Playback

-- | What is playing now, from the cache; Nothing when the player is idle.
getNowPlaying :: Device -> IO (Maybe Track)
getNowPlaying = readState (.live.nowPlaying)

-- | Play, pause or stop, from the cache.
getPlayState :: Device -> IO PlayState
getPlayState = readState (.live.playState)

-- | Set the player to play, pause or stop.
setPlayState :: Device -> PlayState -> IO ()
setPlayState dev ps = voidCall dev (SetPlayState dev.heos.pid ps)

-- | Resume playback.
play :: Device -> IO ()
play dev = ensureOn dev >> setPlayState dev Play

-- | Replace the queue with this item and start playing it.
playItem :: Device -> Playable -> IO ()
playItem dev pl = ensureOn dev >> enqueue dev AddReplaceAndPlay pl

-- | Replace the queue with the first item, append the rest, start playing.
playAll :: Device -> [Playable] -> IO ()
playAll _ [] = pure ()
playAll dev (item : items) = playItem dev item >> forM_ items (enqueue dev AddToEnd)

-- | Stop playback.
stop :: Device -> IO ()
stop dev = setPlayState dev Stop

-- | Pause playback.
pause :: Device -> IO ()
pause dev = setPlayState dev Pause

-- | Skip to the next track in the queue.
next :: Device -> IO ()
next dev = voidCall dev (PlayNext dev.heos.pid)

-- | Go back to the previous track in the queue.
prev :: Device -> IO ()
prev dev = voidCall dev (PlayPrevious dev.heos.pid)

-- * Volume

-- | The volume level, 0 to 100, from the cache.
getVolume :: Device -> IO Int
getVolume = readState (.live.volume)

-- | Whether the sound is muted, from the cache.
getMute :: Device -> IO OnOff
getMute = readState (.live.muted)

-- | Set the volume level, 0 to 100.
setVolume :: Device -> Int -> IO ()
setVolume dev vol = voidCall dev (SetVolume dev.heos.pid vol)

-- | Raise the volume by this step.
volumeUp :: Device -> Int -> IO ()
volumeUp dev vol = voidCall dev (VolumeUp dev.heos.pid vol)

-- | Lower the volume by this step.
volumeDown :: Device -> Int -> IO ()
volumeDown dev vol = voidCall dev (VolumeDown dev.heos.pid vol)

-- | Toggle mute: muted becomes unmuted and back. The level is kept.
toggleMute :: Device -> IO ()
toggleMute dev = voidCall dev (ToggleMute dev.heos.pid)

-- | Mute or unmute outright, whatever the state was: On silences, Off brings
--   the sound back. The level is kept.
setMute :: Device -> OnOff -> IO ()
setMute dev state = voidCall dev (SetMute dev.heos.pid state)

-- * Search

-- | Search one source with the criterion its catalogue entry gives for the kind.
search :: Device -> SourceId -> SearchCriteriaId -> Text -> IO [Found]
search dev sid scid query = do
  results <- call dev (Search sid query scid Nothing)
  pure . mapMaybe (toFound sid) $ results

-- | Принимает вид поиска (артист, альбом, трек) и возвращает, где и как
--   искать: id первого доступного источника и id этого вида поиска на нём.
--   Номера у источников свои: "Artist" на Tidal одно число, на Deezer другое.
--   Nothing, если ни один источник так искать не умеет.
whereToSearch :: Device -> SearchKind -> IO (Maybe (SourceId, SearchCriteriaId))
whereToSearch dev kind = readState (listToMaybe . searchable kind . (.catalogue)) dev

-- * Queue

--
-- Don’t call this function sequentially.
--
-- If this function is called several times in a row without waiting for
-- `player_queue_changed` event, the Heos player is gonna crash.
enqueueUnsettled :: Device -> QueueMode -> Playable -> IO ()
enqueueUnsettled dev qm playable = voidCall dev $ case playable of
  PlayTrack sid cid mid -> AddTrackToQueue pid sid cid mid qm
  PlayContainer sid cid -> AddContainerToQueue pid sid cid qm
 where
  pid = dev.heos.pid

-- | Add a track or a container to the queue in the given mode.
enqueue :: Device -> QueueMode -> Playable -> IO ()
enqueue dev mode playable = do
  events <- subscribe dev.heos
  enqueueUnsettled dev mode playable
  void . timeout queueSettleTimeout $ untilQueueChanged events
 where
  queueSettleTimeout = toMicros (Seconds 3)

  untilQueueChanged chan =
    atomically (readTChan chan) >>= \(HeosEvent name params) -> do
      let mbMsgPid = lookupParam "pid" params >>= fmap PlayerId . readMaybe . T.unpack
      unless (name == "player_queue_changed" && (Just dev.heos.pid == mbMsgPid)) (untilQueueChanged chan)

-- | The whole queue, asked from the device each time.
showQueue :: Device -> IO [QueueItem]
showQueue dev = call dev (GetQueue dev.heos.pid Nothing)

-- | Empty the queue.
clearQueue :: Device -> IO ()
clearQueue dev = voidCall dev (ClearQueue dev.heos.pid)

-- * Power

-- | The amplifier's power, over telnet; AvrUnavailable without the telnet line.
getPower :: Device -> IO OnOff
getPower dev = do
  conn <- maybe (throwIO AvrUnavailable) pure dev.avr
  sendAvrCommand conn GetPower

-- | Switch the amplifier on or to standby, over telnet; AvrUnavailable without the telnet line.
setPower :: Device -> OnOff -> IO ()
setPower dev state = do
  conn <- maybe (throwIO AvrUnavailable) pure dev.avr
  sendAvrCommand conn (SetPower state)

-- | Switch the amplifier on.
turnOn :: Device -> IO ()
turnOn dev = setPower dev On

-- | Switch the amplifier to standby.
turnOff :: Device -> IO ()
turnOff dev = setPower dev Off

-- | Switch the amplifier on if it is off, before playing. Left alone, the
--   player wakes it some seconds after the play command. Does nothing
--   without the telnet line, and a telnet failure is not a reason not to
--   play: the error is logged by the line and swallowed here.
ensureOn :: Device -> IO ()
ensureOn dev = forM_ dev.avr $ \_ ->
  (getPower dev >>= \pow -> when (pow == Off) (turnOn dev)) `catch` \(_ :: AvrError) -> pure ()

-- * Helper functions

-- | Read one field of the live state.
readState :: (DeviceState -> a) -> Device -> IO a
readState act device = act <$> readTVarIO device.state

-- | Send a HEOS command for this device and wait for the reply.
call :: Device -> Command a -> IO a
call device = sendCommand device.heos

-- | Send a HEOS command and drop the reply.
voidCall :: Device -> Command a -> IO ()
voidCall = (void .) . call

-- | Все источники, где сейчас можно искать этот вид, вместе с номером
--   поиска на каждом: для треков на Tidal это (10, 3).
searchable :: SearchKind -> Catalogue -> [(SourceId, SearchCriteriaId)]
searchable kind cat =
  [ (s.sid, scid)
  | s <- cat.sources
  , s.available
  , isJust s.serviceUsername
  , Just scid <- [Map.lookup s.sid cat.criteria >>= criterionFor kind]
  ]
