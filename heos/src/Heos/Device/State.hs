-- |
-- Module      : Heos.Device.State
-- Description : Reading the state of a device and keeping it current
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The state is read once when the connection opens, and then follows
-- the events the device sends.
module Heos.Device.State (
  initialize,
  eventTracker,
  refreshCatalogue,
  services,
  told,
  patiently,
  searchBy,
  DeviceState (..),
  Catalogue (..),
  LiveState (..),
) where

import Control.Applicative ((<|>))
import Control.Monad (forM, forever)
import Control.Monad.Reader (asks)
import Data.Map.Strict (Map, fromList)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust)
import Data.Text (unpack)
import Data.Void (Void)
import Heos.Command.Heos (Command (..))
import Heos.Connection.Heos (getPlayer, getPlayerId, sendCommand, sendEventCommand)
import Heos.Connection.Heos.Types (HeosEnv (..), HeosM)
import Heos.Device.Parameters (HeosParams (..))
import Heos.Device.Types (Catalogue (..), DeviceState (..), LiveState (..))
import Heos.Envelope.Heos (HeosEvent (..), eventPid)
import Heos.Error (CommandError (..))
import Heos.Logger (Severity (..), logMsg)
import Heos.ToParam (fromParam)
import Heos.Types (
  Account (..),
  MusicSource (..),
  OnOff (..),
  PlayerId,
  SearchCriteriaId,
  SearchCriterion,
  SearchKind (TrackKind),
  SourceId,
  Track,
  criterionFor,
 )
import Heos.Url (lookupParam, renderUrlParams)
import Text.Read (readMaybe)
import UnliftIO (MonadUnliftIO, TChan, TVar, atomically, catch, displayException, handle, modifyTVar', readTChan, readTVarIO, throwIO, try)
import UnliftIO.Concurrent (threadDelay)

-- | Read everything about the device: its players, sources and
--   account, and what it is doing now. Signs in with the account of
--   the parameters when the device is signed out.
initialize :: HeosM DeviceState
initialize = do
  _ <- sendEventCommand (RegisterForChangeEvents Off)
  catalogue <- getCatalogue Map.empty
  live <- getLiveState
  _ <- sendEventCommand (RegisterForChangeEvents On)
  pure DeviceState{catalogue, live}

-- Reads what the device is: account, players, sources and how to search them.
-- Takes the search criteria known so far.
getCatalogue :: Map SourceId [SearchCriterion] -> HeosM Catalogue
getCatalogue known = do
  account <- sendCommand AccountCheck >>= maybe signIn (pure . Just)
  players <- sendCommand GetPlayers
  player <- getPlayer
  sources <- sendCommand GetMusicSources
  criteria <- fromList . catMaybes <$> forM sources (\ms -> fmap (ms.sid,) <$> criteriaOf ms)
  pure Catalogue{sources, players, criteria, account, player}
 where
  -- One source that does not tell how to search it keeps what was known
  -- about it; the rest of the device works. Silence may only mean that the
  -- device is waking up, so a silent source is asked once more.
  criteriaOf ms =
    (Just <$> ask) `catch` (\case NoReply -> Just <$> ask; e -> throwIO e) `catch` \e ->
      (Map.lookup ms.sid known <|> (if forGood e then Just [] else Nothing)) <$ logMsg Warn ("Cannot read how to search in " <> unpack ms.name <> ": " <> displayException e)
   where
    ask = patiently $ sendCommand (GetSearchCriteria ms.sid)
  -- "Command could not be executed": this source has no search. But after a
  -- system error, a busy device or silence nothing is known, and the source is
  -- left out of the criteria, to be asked about later.
  forGood = \case
    Refused (Just eid) _ -> eid `notElem` [12, 13]
    _ -> False

-- | Read again what the device is: its account, its players, its sources and
--   how to search them. Throws 'CommandError' when that fails, and then the
--   state is as before.
refreshCatalogue :: TVar DeviceState -> HeosM ()
refreshCatalogue state = do
  known <- (.catalogue.criteria) <$> readTVarIO state
  catalogue <- getCatalogue known
  atomically . modifyTVar' state $ \s -> s{catalogue}

-- | Asks a busy device once more, a second later: "Processing previous
-- command" passes by itself.
patiently :: (MonadUnliftIO m) => m a -> m a
patiently ask =
  ask `catch` \case
    Refused (Just 13) _ -> threadDelay 1_000_000 >> ask
    e -> throwIO e

-- Reads what the device is doing: track, volume, mute, play state, repeat mode.
getLiveState :: HeosM LiveState
getLiveState = do
  pid <- getPlayerId
  nowPlaying <- askTrack pid
  volume <- sendCommand (GetVolume pid)
  muted <- sendCommand (GetMute pid)
  playState <- sendCommand (GetPlayState pid)
  (repeatMode, shuffle) <- sendCommand (GetPlayMode pid)
  pure LiveState{nowPlaying, volume, muted, playState, repeatMode, shuffle}

-- The track that is playing. When the device refuses to name it, or the
-- library cannot read it, that is logged and gives Nothing: no reason to
-- lose the whole device. Silence is one: the connection may be dead.
askTrack :: PlayerId -> HeosM (Maybe Track)
askTrack pid =
  patiently (sendCommand (GetNowPlayingMedia pid)) `catch` \case
    NoReply -> throwIO NoReply
    why -> Nothing <$ logMsg Warn ("Cannot read the track that is playing: " <> displayException why)

-- Signs in with the account of the parameters, if one is given. When the
-- device does not accept it, that is logged and gives Nothing: the radio, the
-- volume and the rest work without an account.
signIn :: HeosM (Maybe Account)
signIn =
  asks (.params.account) >>= \case
    Nothing -> pure Nothing
    Just creds ->
      try (sendCommand (AccountSignIn creds)) >>= \case
        Right acc -> acc <$ logMsg Info "Signed in"
        Left NoReply -> throwIO NoReply
        Left why -> Nothing <$ logMsg Warn ("Sign-in failed, streaming is off: " <> displayException why)

-- | Keep the state current: read events from the channel forever and
--   write what they change into the state.
eventTracker :: TChan HeosEvent -> TVar DeviceState -> HeosM Void
eventTracker chan state =
  forever $
    atomically (readTChan chan) >>= \event@(HeosEvent name p) -> do
      pid <- getPlayerId
      let isOurEvent = maybe True (== pid) (eventPid event)
      case name of
        -- always check (doesn't have PID in events)
        "user_changed" -> noted event >> handle (skipped "Catalogue") (refreshCatalogue state)
        "sources_changed" -> noted event >> handle (skipped "Catalogue") (refreshCatalogue state)
        -- skip events from other players
        _ | not isOurEvent -> pure ()
        -- guaranteed to be our events
        "player_volume_changed" -> do
          noted event
          readable "level" (lookupParam "level" p >>= readMaybe . unpack) $ \volume -> update $ \s -> s{live = s.live{volume}}
          readable "mute" (lookupParam "mute" p >>= fromParam) $ \muted -> update $ \s -> s{live = s.live{muted}}
        "player_state_changed" -> do
          noted event
          readable "state" (lookupParam "state" p >>= fromParam) $ \playState -> update $ \s -> s{live = s.live{playState}}
        "player_now_playing_changed" -> do
          noted event
          handle (skipped "Now playing") $ do
            nowPlaying <- askTrack pid
            update $ \s -> s{live = s.live{nowPlaying}}
        "player_now_playing_progress" -> pure ()
        "repeat_mode_changed" -> do
          noted event
          readable "repeat" (lookupParam "repeat" p >>= fromParam) $ \repeatMode -> update $ \s -> s{live = s.live{repeatMode}}
        "shuffle_mode_changed" -> do
          noted event
          readable "shuffle" (lookupParam "shuffle" p >>= fromParam) $ \shuffle -> update $ \s -> s{live = s.live{shuffle}}
        _ -> noted event
 where
  update = atomically . modifyTVar' state
  noted (HeosEvent name p) = logMsg Debug ("Event " <> unpack name <> " " <> unpack (renderUrlParams p))
  readable :: String -> Maybe a -> (a -> HeosM ()) -> HeosM ()
  readable what value act = maybe (logMsg Warn ("Event without a readable " <> what <> ", the state is kept")) act value
  skipped :: String -> CommandError -> HeosM ()
  skipped what e = logMsg Warn (what <> ": " <> displayException e)

-- | The music services whose music can be searched, signed in or not: Tidal,
--   but not TuneIn, which has only radio, and not Amazon, which the device
--   does not let anyone search.
services :: Catalogue -> [MusicSource]
services cat = [s | s <- cat.sources, isJust (searchBy s.sid TrackKind cat)]

-- | The source's own number for a search of this kind: an album is 2 on
--   Tidal and may be 7 elsewhere.
searchBy :: SourceId -> SearchKind -> Catalogue -> Maybe SearchCriteriaId
searchBy sid kind cat = Map.lookup sid cat.criteria >>= criterionFor kind

-- | Whether the device has told how this source is searched, even if only that
--   it is not.
told :: Catalogue -> SourceId -> Bool
told cat sid = Map.member sid cat.criteria
