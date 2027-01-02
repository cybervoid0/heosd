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
  getPlayState,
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
  getServices,
  findService,
  isSignedIn,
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

import Control.Applicative ((<|>))
import Control.Monad (forM_, guard, unless, void, when)
import Control.Monad.Reader (asks)
import Data.List (find, unsnoc)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime)
import Heos.Command.Avr (AvrCommand (..))
import Heos.Command.Heos (Command (..), Page (..), Range (..))
import Heos.Connection.Avr (sendAvrCommand)
import Heos.Connection.Heos (getPlayerId, sendCommand, subscribe)
import Heos.Device.State (patiently, refreshCatalogue, searchBy, services, told)
import Heos.Device.Types (Catalogue (..), DeviceEnv (..), DeviceM, DeviceState (..), LiveState (..), onAvr, onHeos)
import Heos.Envelope.Heos (HeosEvent (..), eventPid)
import Heos.Error (AvrError (..), CommandError (..))
import Heos.Lock (oneAtATime)
import Heos.Time (toMicros)
import Heos.Types
import Heos.Url (lookupParam)
import UnliftIO.Exception (catch, throwIO)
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
playAll items =
  traverse addition items >>= \case
    [] -> pure False
    first : rest -> do
      ensureOn
      untilPlaying $ enqueue AddReplaceAndPlay first >> forM_ rest (enqueue AddToEnd)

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

-- | The music services that can be searched on this device, whether somebody
--   is signed in to them or not: see 'isSignedIn'. Spotify and Amazon Music
--   are not here, the device does not let anyone search them.
getServices :: DeviceM [MusicSource]
getServices = services <$> catalogueThat knowsAll

-- | One of 'getServices' by its name, in any letter case. 'Left' is those there
--   are, when none has this name.
--
-- > tidal <- findService "tidal"
findService :: Text -> DeviceM (Either [MusicSource] MusicSource)
findService name = (\cat -> maybe (Left (services cat)) Right (named cat)) <$> catalogueThat (\cat -> isJust (named cat) || knowsAll cat)
 where
  named = find (\s -> T.toCaseFold s.name == T.toCaseFold name) . services

-- There are services, and each has told how it is searched.
knowsAll :: Catalogue -> Bool
knowsAll cat = not (null (services cat)) && and [told cat s.sid | s <- cat.sources, s.sourceType == "music_service"]

-- | Whether somebody is signed in to this music service. The service is
--   asked, by a small search, which takes about half a second. Throws
--   'CommandError' when it has some other trouble, which tells nothing about
--   the account.
isSignedIn :: SourceId -> DeviceM Bool
isSignedIn sid =
  (True <$ patiently (searchIn sid TrackKind "a" (Just (Range 0 0)))) `catch` \case
    NotSignedIn -> pure False
    e -> throwIO e

-- | Search a music service by name for an artist, album, track or playlist,
--   and return what of the results can be played. The service is one of
--   'getServices'. Throws 'NotSignedIn' when nobody is signed in to it, and
--   'NotSearchable' when it cannot be searched for this kind.
--
-- > albums <- search tidal.sid AlbumKind "Kind of Blue"
search :: SourceId -> SearchKind -> Text -> DeviceM [Found]
search sid kind query = mapMaybe (toFound sid) <$> searchIn sid kind query Nothing

searchIn :: SourceId -> SearchKind -> Text -> Maybe Range -> DeviceM [SearchResult]
searchIn sid kind query range = do
  cat <- catalogueThat (`told` sid)
  scid <- maybe (throwIO NotSearchable) pure (searchBy sid kind cat)
  call (Search sid query scid range)

-- The catalogue, read anew when it is not complete enough: the device may
-- have been too busy to tell everything when it was asked.
catalogueThat :: (Catalogue -> Bool) -> DeviceM Catalogue
catalogueThat complete = do
  cat <- readState (.catalogue)
  if complete cat then pure cat else (anew `catch` enough cat) >> readState (.catalogue)
 where
  anew = asks (.state) >>= onHeos . refreshCatalogue
  -- A busy device is no reason to lose the services that are known.
  enough cat e = when (null (services cat)) $ throwIO (e :: CommandError)

-- | Search TuneIn for radio stations by name or genre. Needs no account.
--   Play one with 'playStation'.
--
-- > stations <- searchStations "jazz"
searchStations :: Text -> DeviceM [Station]
searchStations txt = mapMaybe toStation <$> call (Search tuneInSource txt stationCriteria Nothing)

-- | The whole queue, asked from the device. Some devices may give only the
--   first 100 tracks, whatever they are asked: then those.
showQueue :: DeviceM [QueueItem]
showQueue = either id id <$> allPages (\range -> forPlayer (`GetQueue` range))

-- | Put these items right after the track that is playing, in the order
--   given.
queueNext :: [Playable] -> DeviceM ()
-- Each one lands right after the playing track and pushes the earlier ones
-- back, so the last is sent first.
queueNext items = traverse addition items >>= mapM_ (enqueue AddPlayNext) . reverse

-- | Put these items at the end of the queue, in the order given.
queueLast :: [Playable] -> DeviceM ()
queueLast items = traverse addition items >>= mapM_ (enqueue AddToEnd)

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
--   Play one with 'playAll'. Throws 'Unreadable' when the device gives only
--   a part of a long list: the missing ones may have the name of one that is
--   about to be deleted.
--
-- > playlists <- getPlaylists
-- > started <- playAll [p.target | p <- playlists, p.name == "Evening"]
getPlaylists :: DeviceM [Playlist]
getPlaylists = allPages (call . GetPlaylists) >>= either partial pure
 where
  partial some = throwIO . Unreadable $ "there are more playlists than the " <> T.show (length some) <> " the device gives"

-- | Delete a saved playlist, one of those 'getPlaylists' returns. This
--   cannot be undone.
deletePlaylist :: Playlist -> DeviceM ()
deletePlaylist = call . DeletePlaylist playlistSource . (.cid)

-- | Whether the receiver is on. Throws 'AvrUnavailable' when the
--   control line is not open, 'AvrDisabled' when there is none: the
--   parameters leave it out, or the address of the player is not known; and
--   'AvrLineDropped' when it drops before the answer.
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

-- Adds one item to the queue, and waits until the device has taken it. The
-- next one waits for that too, even when the caller of this one is gone: two
-- at a time restart the network module of a MODEL 60n.
enqueue :: QueueMode -> Addition -> DeviceM ()
enqueue mode add = do
  lock <- asks (.queueLock)
  oneAtATime lock . void . waitForEvent (\e -> e.name == "player_queue_changed") 3 . voidForPlayer $ \pid -> add pid mode

-- The command that puts something in the queue, but for the player and the
-- place.
type Addition = PlayerId -> QueueMode -> Command ()

addition :: Playable -> DeviceM Addition
addition = \case
  PlayTrack sid mid -> pure $ \pid -> AddTrackToQueue pid sid Nothing mid
  PlayContainer sid cid -> pure $ container sid cid
  PlayArtist sid cid -> container sid <$> artistTracks sid cid
 where
  container sid cid pid = AddContainerToQueue pid sid cid

-- The container with the tracks of an artist, found inside the artist's own.
-- It is called "Tracks" on Tidal, "Top Tracks" on Deezer and "artist_tracks"
-- on Qobuz, next to "Albums" and "Similar Artists".
artistTracks :: SourceId -> ContainerId -> DeviceM ContainerId
artistTracks sid artist = call (BrowseContainer sid artist Nothing) >>= maybe (throwIO NoTracks) pure . listToMaybe . mapMaybe tracks
 where
  tracks item = guard (item.container && "track" `T.isInfixOf` T.toCaseFold item.name) >> item.cid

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
-- Each part begins with the last item already read, and brings nothing that
-- was read before. When it does not fit, the list has changed meanwhile, or
-- the device ignores ranges. Then all of it is read again. The same answer
-- twice means that the device gives no more than this: 'Left' is that part
-- of the list. A list that keeps changing is 'Unreadable'.
--
-- Some devices do not say how long the list is. Then a list of 50 or more
-- may be longer, and is read until a part brings nothing new.
allPages :: (Eq a) => (Maybe Range -> DeviceM (Page a)) -> DeviceM (Either [a] [a])
allPages ask' = go (5 :: Int) Nothing
 where
  go tries before = do
    page <- ask' Nothing
    rest page.total page.items >>= \case
      Right items -> pure (Right items)
      Left amiss@(items, _)
        | Just amiss == before -> pure (Left items)
        | tries <= 1 -> throwIO (Unreadable "a list that keeps changing while it is read")
        | otherwise -> go (tries - 1) (Just amiss)

  -- Left when a part does not fit: what was read until then, and that part.
  rest total items = case unsnoc items of
    Just (_, latest) | maybe (have >= 50) (have <) total -> do
      part <- (Just <$> ask' (Just (Range (have - 1) (have + 98)))) `catch` refused
      case part of
        Just Page{items = first : new, total = total'}
          | first == latest
          , and ((==) <$> total <*> total')
          , not (any (`elem` items) new)
          , -- Only some of the parts may say how long the list is.
            known <- total <|> total'
          , not (null new && maybe False (have <) known) ->
              if null new then pure (Right items) else rest known (items <> new)
        _ -> pure (Left (items, part))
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
