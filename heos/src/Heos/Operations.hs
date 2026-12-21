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
import Data.Text qualified as T
import Heos.Command.Avr (AvrCommand (..))
import Heos.Command.Heos (Command (..))
import Heos.Connection.Avr.Avr (sendAvrCommand)
import Heos.Connection.Heos.Heos (getPlayerId, sendCommand, subscribe)
import Heos.Device.Types (Catalogue (..), DeviceEnv (..), DeviceM, DeviceState (..), LiveState (..), onAvr, onHeos)
import Heos.Envelope.Heos (HeosEvent (..))
import Heos.Error (AvrError (..))
import Heos.Time (Seconds (..), toMicros)
import Heos.Types
import Heos.Url (lookupParam)
import Text.Read (readMaybe)
import UnliftIO.Exception (catch, throwIO)
import UnliftIO.STM (atomically, readTChan, readTVarIO)
import UnliftIO.Timeout (timeout)

-- * Catalogue

-- | All players the device knows of, from the catalogue.
getPlayers :: DeviceM [Player]
getPlayers = readState (.catalogue.players)

-- | All music sources, from the catalogue.
getSources :: DeviceM [MusicSource]
getSources = readState (.catalogue.sources)

snapshot :: DeviceM LiveState
snapshot = readState (.live)

-- * Playback

-- | What is playing now, from the cache; Nothing when the player is idle.
getNowPlaying :: DeviceM (Maybe Track)
getNowPlaying = readState (.live.nowPlaying)

-- | What is playing now, asked from the device itself. For the moment
--   right after a start: the cache follows events and may be a step behind.
askNowPlaying :: DeviceM (Maybe Track)
askNowPlaying = forPlayer GetNowPlayingMedia

-- | Play, pause or stop, from the cache.
getPlayState :: DeviceM PlayState
getPlayState = readState (.live.playState)

-- | Set the player to play, pause or stop.
setPlayState :: PlayState -> DeviceM ()
setPlayState ps = voidForPlayer (`SetPlayState` ps)

-- | Resume playback.
play :: DeviceM ()
play = ensureOn >> setPlayState Play

-- | Replace the queue with this item and start playing it.
playItem :: Playable -> DeviceM ()
playItem pl = ensureOn >> enqueue AddReplaceAndPlay pl

-- | Replace the queue with the first item, append the rest, start playing.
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

-- * Volume

-- | The volume level, 0 to 100, from the cache.
getVolume :: DeviceM Int
getVolume = readState (.live.volume)

-- | Whether the sound is muted, from the cache.
getMute :: DeviceM OnOff
getMute = readState (.live.muted)

-- | Set the volume level, 0 to 100.
setVolume :: Int -> DeviceM ()
setVolume vol = voidForPlayer (`SetVolume` vol)

-- | Raise the volume by this step.
volumeUp :: Int -> DeviceM ()
volumeUp vol = voidForPlayer (`VolumeUp` vol)

-- | Lower the volume by this step.
volumeDown :: Int -> DeviceM ()
volumeDown vol = voidForPlayer (`VolumeDown` vol)

-- | Toggle mute: muted becomes unmuted and back. The level is kept.
toggleMute :: DeviceM ()
toggleMute = voidForPlayer ToggleMute

-- | Mute or unmute outright, whatever the state was: On silences, Off brings
--   the sound back. The level is kept.
setMute :: OnOff -> DeviceM ()
setMute state = voidForPlayer (`SetMute` state)

-- * Search

-- | Search one source with the criterion its catalogue entry gives for the kind.
search :: SourceId -> SearchCriteriaId -> Text -> DeviceM [Found]
search sid scid query = do
  results <- call (Search sid query scid Nothing)
  pure . mapMaybe (toFound sid) $ results

-- | Принимает вид поиска (артист, альбом, трек) и возвращает, где и как
--   искать: id первого доступного источника и id этого вида поиска на нём.
--   Номера у источников свои: "Artist" на Tidal одно число, на Deezer другое.
--   Nothing, если ни один источник так искать не умеет.
whereToSearch :: SearchKind -> DeviceM (Maybe (SourceId, SearchCriteriaId))
whereToSearch kind = readState (listToMaybe . searchable kind . (.catalogue))

-- * Queue

--
-- Don’t call this function sequentially.
--
-- If this function is called several times in a row without waiting for
-- `player_queue_changed` event, the Heos player is gonna crash.
enqueueUnsettled :: QueueMode -> Playable -> DeviceM ()
enqueueUnsettled qm playable = voidForPlayer $ \pid -> case playable of
  PlayTrack sid cid mid -> AddTrackToQueue pid sid cid mid qm
  PlayContainer sid cid -> AddContainerToQueue pid sid cid qm

-- | Add a track or a container to the queue in the given mode.
enqueue :: QueueMode -> Playable -> DeviceM ()
enqueue mode playable = void $ waitForEvent (\e -> e.name == "player_queue_changed") (Seconds 3) (enqueueUnsettled mode playable)

-- | Выполняет действие и говорит, пошёл ли после него звук.
untilPlaying :: DeviceM () -> DeviceM Bool
untilPlaying = waitForEvent startedPlaying (Seconds 25)
 where
  startedPlaying e = e.name == "player_state_changed" && lookupParam "state" e.params == Just "play"

waitForEvent :: (HeosEvent -> Bool) -> Seconds -> DeviceM () -> DeviceM Bool
waitForEvent wanted waitingTime action = do
  events <- onHeos subscribe
  ownPid <- onHeos getPlayerId
  action
  isJust <$> timeout (toMicros waitingTime) (go events ownPid)
 where
  go chan ownPid =
    atomically (readTChan chan) >>= \event -> do
      let mbMsgPid = lookupParam "pid" event.params >>= fmap PlayerId . readMaybe . T.unpack
      unless (Just ownPid == mbMsgPid && wanted event) (go chan ownPid)

-- | The whole queue, asked from the device each time.
showQueue :: DeviceM [QueueItem]
showQueue = forPlayer (`GetQueue` Nothing)

-- | Empty the queue.
clearQueue :: DeviceM ()
clearQueue = voidForPlayer ClearQueue

jumpToItem :: Int -> DeviceM ()
jumpToItem qid = voidForPlayer (`PlayQueueItem` QueueId qid)

queueRemoveAt :: [Int] -> DeviceM ()
queueRemoveAt qids = voidForPlayer (`RemoveFromQueue` (QueueId <$> qids))

-- * Power

-- | The amplifier's power, over telnet; AvrUnavailable without the telnet line.
getPower :: DeviceM OnOff
getPower = onAvr (sendAvrCommand GetPower) >>= maybe (throwIO AvrUnavailable) pure

-- | Switch the amplifier on or to standby, over telnet; AvrUnavailable without the telnet line.
setPower :: OnOff -> DeviceM ()
setPower state = onAvr (sendAvrCommand (SetPower state)) >>= maybe (throwIO AvrUnavailable) pure

-- | Switch the amplifier on.
turnOn :: DeviceM ()
turnOn = setPower On

-- | Switch the amplifier to standby.
turnOff :: DeviceM ()
turnOff = setPower Off

-- | Switch the amplifier on if it is off, before playing. Left alone, the
--   player wakes it some seconds after the play command. Does nothing
--   without the telnet line, and a telnet failure is not a reason not to
--   play: the error is logged by the line and swallowed here.
ensureOn :: DeviceM ()
ensureOn = do
  hasLine <- asks (isJust . (.avr))
  when hasLine $
    (getPower >>= \pow -> when (pow == Off) turnOn) `catch` \(_ :: AvrError) -> pure ()

-- * Helper functions

-- | Read one field of the live state.
readState :: (DeviceState -> a) -> DeviceM a
readState pick = asks (.state) >>= fmap pick . readTVarIO

-- | Send a HEOS command for this device and wait for the reply.
call :: Command a -> DeviceM a
call = onHeos . sendCommand

-- | Команда, которой первым аргументом нужен pid этого плеера: берёт pid
--   из соединения, подставляет и отправляет.
--   Пример: forPlayer (`GetQueue` Nothing), forPlayer GetVolume
forPlayer :: (PlayerId -> Command a) -> DeviceM a
forPlayer cmd = onHeos getPlayerId >>= call . cmd

-- | То же, что 'forPlayer', но ответ отбрасывается.
voidForPlayer :: (PlayerId -> Command a) -> DeviceM ()
voidForPlayer = void . forPlayer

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
