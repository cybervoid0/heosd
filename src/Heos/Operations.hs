module Heos.Operations (
  -- * Catalogue
  getPlayers,
  getSources,
  getSearchable,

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
  mute,
  setMute,

  -- * Search
  search,
  findSource,
  findMany,
  findOne,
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

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (catch, throwIO)
import Control.Monad (forM_, void, when)
import Data.Map qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Command.Avr (AvrCommand (..))
import Heos.Command.Heos (Command (..))
import Heos.Connection (HeosConnection (..), sendCommand)
import Heos.Connection.Avr (sendAvrCommand)
import Heos.Device (Catalogue (..), Device (..), DeviceState (..), LiveState (..))
import Heos.Error (AvrError (..), CommandError (..))
import Heos.Types

-- * Catalogue

-- | All players the device knows of, from the catalogue.
getPlayers :: Device -> IO [Player]
getPlayers = readState (.catalogue.players)

-- | All music sources, from the catalogue.
getSources :: Device -> IO [MusicSource]
getSources = readState (.catalogue.sources)

-- | Sources that can search for this kind: available, signed in, with a matching criterion.
getSearchable :: Device -> SearchKind -> IO [SourceId]
getSearchable dev kind = readState (\d -> searchable kind d.catalogue) dev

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
mute :: Device -> IO ()
mute dev = voidCall dev (ToggleMute dev.heos.pid)

-- | Mute or unmute outright, whatever the state was: On silences, Off brings
--   the sound back. The level is kept.
setMute :: Device -> OnOff -> IO ()
setMute dev state = voidCall dev (SetMute dev.heos.pid state)

-- * Search

-- | Search one source with the criterion its catalogue entry gives for the kind.
search :: Device -> SourceId -> SearchKind -> Text -> IO [Found]
search dev sid kind query = do
  state <- readTVarIO dev.state
  criteria <- orProtocol ("unknown source " <> T.pack (show sid)) (Map.lookup sid state.catalogue.criteria)
  scid <- orProtocol ("source has no " <> T.pack (show kind) <> " search") (criterionFor kind criteria)
  results <- call dev (Search sid query scid Nothing)
  pure . mapMaybe (toFound sid) $ results
 where
  orProtocol msg = maybe (throwIO (Unreadable msg)) pure

-- | The first source that can search for this kind; Unreadable when none can.
findSource :: Device -> SearchKind -> IO SourceId
findSource dev kind =
  getSearchable dev kind >>= \case
    [] -> throwIO $ Unreadable "No searchable source"
    (found : _) -> pure found

-- | Search without naming the source: findSource picks it.
findMany :: Device -> SearchKind -> Text -> IO [Found]
findMany dev kind query = do
  sourceId <- findSource dev kind
  search dev sourceId kind query

-- | The first result of findMany; Unreadable when nothing is found.
findOne :: Device -> SearchKind -> Text -> IO Found
findOne dev kind query =
  findMany dev kind query >>= \case
    [] -> throwIO (Unreadable "Search result is empty")
    (track : _) -> pure track

-- * Queue

-- | Add a track or a container to the queue in the given mode.
enqueue :: Device -> QueueMode -> Playable -> IO ()
enqueue dev qm playable = voidCall dev $ case playable of
  PlayTrack sid cid mid -> AddTrackToQueue pid sid cid mid qm
  PlayContainer sid cid -> AddContainerToQueue pid sid cid qm
 where
  pid = dev.heos.pid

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

searchable :: SearchKind -> Catalogue -> [SourceId]
searchable kind cat =
  [ s.sid
  | s <- cat.sources
  , s.available
  , isJust s.serviceUsername
  , isJust (Map.lookup s.sid cat.criteria >>= criterionFor kind)
  ]
