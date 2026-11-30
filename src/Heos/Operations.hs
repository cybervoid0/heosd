module Heos.Operations (
  getPlayers,
  getSources,
  getNowPlaying,
  getVolume,
  getPlayState,
  setVolume,
  volumeUp,
  volumeDown,
  mute,
  getSearchable,
  search,
  enqueue,
  showQueue,
  clearQueue,
  next,
  prev,
  getPower,
  playItem,
  playAll,
  play,
  stop,
  pause,
  turnOn,
  turnOff,
) where

import Control.Concurrent.STM (readTVarIO)
import Control.Exception (throwIO)
import Control.Monad (forM_, void)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Heos.Command.Avr (AvrCommand (..))
import Heos.Command.Heos (Command (..))
import Heos.Connection (HeosConnection (..), sendCommand)
import Heos.Connection.Avr (sendAvrCommand)
import Heos.Device (Catalogue (..), Device (..), LiveState (..), searchable)
import Heos.Error (AvrError (..), CommandError (..))
import Heos.Types

-- Heos functions

getPlayers :: Device -> [Player]
getPlayers dev = dev.catalogue.players

getSources :: Device -> [MusicSource]
getSources dev = dev.catalogue.sources

getNowPlaying :: Device -> IO (Maybe Track)
getNowPlaying dev = readState dev (.nowPlaying)

getVolume :: Device -> IO Int
getVolume dev = readState dev (.volume)

getPlayState :: Device -> IO PlayState
getPlayState dev = readState dev (.playState)

setPlayState :: Device -> PlayState -> IO ()
setPlayState dev ps = vCall dev (SetPlayState dev.heos.pid ps)

setVolume :: Device -> Int -> IO ()
setVolume dev vol = vCall dev (SetVolume dev.heos.pid vol)

volumeUp :: Device -> Int -> IO ()
volumeUp dev vol = vCall dev (VolumeUp dev.heos.pid vol)

volumeDown :: Device -> Int -> IO ()
volumeDown dev vol = vCall dev (VolumeDown dev.heos.pid vol)

mute :: Device -> IO ()
mute dev = vCall dev (ToggleMute dev.heos.pid)

getSearchable :: Device -> SearchKind -> [SourceId]
getSearchable dev kind = searchable kind dev.catalogue

search :: Device -> SourceId -> SearchKind -> Text -> IO [Found]
search dev sid kind query = do
  criteria <- orProtocol ("unknown source " <> T.pack (show sid)) (Map.lookup sid dev.catalogue.criteria)
  scid <- orProtocol ("source has no " <> T.pack (show kind) <> " search") (criterionFor kind criteria)
  results <- call dev (Search sid query scid Nothing)
  pure . mapMaybe (toFound sid) $ results
 where
  orProtocol msg = maybe (throwIO (Unreadable msg)) pure

enqueue :: Device -> QueueMode -> Playable -> IO ()
enqueue dev qm playable = vCall dev $ case playable of
  PlayTrack sid cid mid -> AddTrackToQueue pid sid cid mid qm
  PlayContainer sid cid -> AddContainerToQueue pid sid cid qm
 where
  pid = dev.heos.pid

showQueue :: Device -> IO [QueueItem]
showQueue dev = call dev (GetQueue dev.heos.pid Nothing)

clearQueue :: Device -> IO ()
clearQueue dev = vCall dev (ClearQueue dev.heos.pid)

next :: Device -> IO ()
next dev = vCall dev (PlayNext dev.heos.pid)

prev :: Device -> IO ()
prev dev = vCall dev (PlayPrevious dev.heos.pid)

playItem :: Device -> Playable -> IO ()
playItem dev = enqueue dev AddReplaceAndPlay

playAll :: Device -> [Playable] -> IO ()
playAll _ [] = pure ()
playAll dev (item : items) = playItem dev item >> forM_ items (enqueue dev AddToEnd)

play :: Device -> IO ()
play dev = setPlayState dev Play

stop :: Device -> IO ()
stop dev = setPlayState dev Stop

pause :: Device -> IO ()
pause dev = setPlayState dev Pause

-- Avr functions

getPower :: Device -> IO OnOff
getPower dev = do
  conn <- maybe (throwIO AvrUnavailable) pure dev.avr
  sendAvrCommand conn GetPower

setPower :: Device -> OnOff -> IO ()
setPower dev state = do
  conn <- maybe (throwIO AvrUnavailable) pure dev.avr
  sendAvrCommand conn (SetPower state)

turnOn :: Device -> IO ()
turnOn dev = setPower dev On

turnOff :: Device -> IO ()
turnOff dev = setPower dev Off

-- private functions

readState :: Device -> (LiveState -> a) -> IO a
readState device = (<$> readTVarIO device.state)

call :: Device -> Command a -> IO a
call device = sendCommand device.heos

vCall :: Device -> Command a -> IO ()
vCall = (void .) . call