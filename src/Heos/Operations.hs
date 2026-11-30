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
  setVolume,
  volumeUp,
  volumeDown,
  mute,

  -- * Search
  search,
  findSource,
  findMany,
  findOne,

  -- * Queue
  enqueue,
  showQueue,
  clearQueue,

  -- * Power
  getPower,
  setPower,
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

-- ** Heos functions

-- * Catalogue

getPlayers :: Device -> [Player]
getPlayers dev = dev.catalogue.players

getSources :: Device -> [MusicSource]
getSources dev = dev.catalogue.sources

getSearchable :: Device -> SearchKind -> [SourceId]
getSearchable dev kind = searchable kind dev.catalogue

-- * Playback

getNowPlaying :: Device -> IO (Maybe Track)
getNowPlaying dev = readState dev (.nowPlaying)

getPlayState :: Device -> IO PlayState
getPlayState dev = readState dev (.playState)

setPlayState :: Device -> PlayState -> IO ()
setPlayState dev ps = voidCall dev (SetPlayState dev.heos.pid ps)

play :: Device -> IO ()
play dev = setPlayState dev Play

playItem :: Device -> Playable -> IO ()
playItem dev = enqueue dev AddReplaceAndPlay

playAll :: Device -> [Playable] -> IO ()
playAll _ [] = pure ()
playAll dev (item : items) = playItem dev item >> forM_ items (enqueue dev AddToEnd)

stop :: Device -> IO ()
stop dev = setPlayState dev Stop

pause :: Device -> IO ()
pause dev = setPlayState dev Pause

next :: Device -> IO ()
next dev = voidCall dev (PlayNext dev.heos.pid)

prev :: Device -> IO ()
prev dev = voidCall dev (PlayPrevious dev.heos.pid)

-- * Volume

getVolume :: Device -> IO Int
getVolume dev = readState dev (.volume)

setVolume :: Device -> Int -> IO ()
setVolume dev vol = voidCall dev (SetVolume dev.heos.pid vol)

volumeUp :: Device -> Int -> IO ()
volumeUp dev vol = voidCall dev (VolumeUp dev.heos.pid vol)

volumeDown :: Device -> Int -> IO ()
volumeDown dev vol = voidCall dev (VolumeDown dev.heos.pid vol)

mute :: Device -> IO ()
mute dev = voidCall dev (ToggleMute dev.heos.pid)

-- * Search

search :: Device -> SourceId -> SearchKind -> Text -> IO [Found]
search dev sid kind query = do
  criteria <- orProtocol ("unknown source " <> T.pack (show sid)) (Map.lookup sid dev.catalogue.criteria)
  scid <- orProtocol ("source has no " <> T.pack (show kind) <> " search") (criterionFor kind criteria)
  results <- call dev (Search sid query scid Nothing)
  pure . mapMaybe (toFound sid) $ results
 where
  orProtocol msg = maybe (throwIO (Unreadable msg)) pure

findSource :: Device -> SearchKind -> IO SourceId
findSource dev kind = case getSearchable dev kind of
  [] -> throwIO $ Unreadable "No searchable source"
  (found : _) -> pure found

findMany :: Device -> SearchKind -> Text -> IO [Found]
findMany dev kind query = do
  sourceId <- findSource dev kind
  search dev sourceId kind query

findOne :: Device -> SearchKind -> Text -> IO Found
findOne dev kind query =
  findMany dev kind query >>= \case
    [] -> throwIO (Unreadable "Search result is empty")
    (track : _) -> pure track

-- * Queue

enqueue :: Device -> QueueMode -> Playable -> IO ()
enqueue dev qm playable = voidCall dev $ case playable of
  PlayTrack sid cid mid -> AddTrackToQueue pid sid cid mid qm
  PlayContainer sid cid -> AddContainerToQueue pid sid cid qm
 where
  pid = dev.heos.pid

showQueue :: Device -> IO [QueueItem]
showQueue dev = call dev (GetQueue dev.heos.pid Nothing)

clearQueue :: Device -> IO ()
clearQueue dev = voidCall dev (ClearQueue dev.heos.pid)

-- * Power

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

-- * Helper functions

readState :: Device -> (LiveState -> a) -> IO a
readState device = (<$> readTVarIO device.state)

call :: Device -> Command a -> IO a
call device = sendCommand device.heos

voidCall :: Device -> Command a -> IO ()
voidCall = (void .) . call