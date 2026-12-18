module Heos.Device.State (
  Catalogue (..),
  DeviceState (..),
  LiveState (..),
  eventTracker,
  initialize,
) where

import Control.Monad (forM, forever)
import Control.Monad.Reader (asks)
import Data.List (find)
import Data.Map.Strict (fromList)
import Data.Text (unpack)
import Data.Void (Void)
import Heos.Command.Heos (Command (..))
import Heos.Connection.Heos.Heos (getPlayerId, sendCommand, sendEventCommand)
import Heos.Connection.Heos.Types (HeosConnection, HeosEnv (..))
import Heos.Device.Parameters (HeosParams (..))
import Heos.Device.Types (Catalogue (..), DeviceState (..), LiveState (..))
import Heos.Envelope.Heos (HeosEvent (..))
import Heos.Error (CommandError (..), ConnectionError (..))
import Heos.Logger (Severity (..), logMsg)
import Heos.ToParam (fromParam)
import Heos.Types (
  Account (..),
  MusicSource (..),
  OnOff (..),
  Player (..),
 )
import Heos.Url (lookupParam, renderUrlParams)
import Text.Read (readMaybe)
import UnliftIO (TChan, TVar, atomically, displayException, handle, modifyTVar', readTChan, throwIO, try)

-- | Everything known about the device, in one cell; 'eventTracker' keeps it current.
initialize :: HeosConnection DeviceState
initialize = do
  _ <- sendEventCommand (RegisterForChangeEvents Off)
  catalogue <- getCatalogue
  live <- getLiveState
  _ <- sendEventCommand (RegisterForChangeEvents On)
  pure DeviceState{catalogue, live}

getCatalogue :: HeosConnection Catalogue
getCatalogue = do
  account <- sendCommand AccountCheck >>= maybe signIn (pure . Just)
  players <- sendCommand GetPlayers
  pid <- getPlayerId
  player <- maybe (throwIO NoPlayers) pure $ find ((== pid) . (.pid)) players
  sources <- sendCommand GetMusicSources
  criteria <- fromList <$> forM sources (\ms -> (ms.sid,) <$> sendCommand (GetSearchCriteria ms.sid))
  pure Catalogue{sources, players, criteria, account, player}

getLiveState :: HeosConnection LiveState
getLiveState = do
  pid <- getPlayerId
  nowPlaying <- sendCommand (GetNowPlayingMedia pid)
  volume <- sendCommand (GetVolume pid)
  muted <- sendCommand (GetMute pid)
  playState <- sendCommand (GetPlayState pid)
  pure LiveState{nowPlaying, volume, muted, playState}

signIn :: HeosConnection (Maybe Account)
signIn =
  asks (.params.account) >>= \case
    Nothing -> pure Nothing
    Just creds ->
      try (sendCommand (AccountSignIn creds)) >>= \case
        Right acc -> acc <$ logMsg Info ("Signed in as " <> maybe "?" (\(Account name) -> unpack name) acc)
        Left (Refused eid msg) -> Nothing <$ logMsg Warn ("Sign-in refused: " <> show (eid, msg) <> ", streaming is off")
        Left other -> throwIO other

eventTracker :: TChan HeosEvent -> TVar DeviceState -> HeosConnection Void
eventTracker chan state =
  forever $
    atomically (readTChan chan) >>= \event@(HeosEvent name p) -> case name of
      "player_volume_changed" -> do
        noted event
        readable "level" (lookupParam "level" p >>= readMaybe . unpack) $ \volume -> update $ \s -> s{live = s.live{volume}}
        readable "mute" (lookupParam "mute" p >>= fromParam) $ \muted -> update $ \s -> s{live = s.live{muted}}
      "player_state_changed" -> do
        noted event
        readable "state" (lookupParam "state" p >>= fromParam) $ \playState -> update $ \s -> s{live = s.live{playState}}
      "player_now_playing_changed" -> do
        pid <- getPlayerId
        noted event
        handle (skipped "Now playing") $ do
          nowPlaying <- sendCommand (GetNowPlayingMedia pid)
          update $ \s -> s{live = s.live{nowPlaying}}
      "player_now_playing_progress" -> pure ()
      "user_changed" -> noted event >> refreshCatalogue
      "sources_changed" -> noted event >> refreshCatalogue
      _ -> noted event
 where
  update = atomically . modifyTVar' state
  -- Every event but progress: that one comes every second and would bury the rest.
  noted (HeosEvent name p) = logMsg Debug ("Event " <> unpack name <> " " <> unpack (renderUrlParams p))

  -- A value the tracker cannot read is not a reason to guess: the state
  -- keeps the old one, and the log says why it did not change.
  readable :: String -> Maybe a -> (a -> HeosConnection ()) -> HeosConnection ()
  readable what value act = maybe (logMsg Warn ("Event without a readable " <> what <> ", the state is kept")) act value

  skipped :: String -> CommandError -> HeosConnection ()
  skipped what e = logMsg Warn (what <> ": " <> displayException e)

  -- A failed re-read keeps the old catalogue; the link is not dropped for it.
  refreshCatalogue =
    handle (skipped "Catalogue") $
      getCatalogue >>= \catalogue -> update $ \s -> s{catalogue}
