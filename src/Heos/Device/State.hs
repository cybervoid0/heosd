module Heos.Device.State (
  Catalogue (..),
  DeviceState (..),
  LiveState (..),
  eventTracker,
  initialize,
) where

import Control.Concurrent.STM (TChan, TVar, atomically, modifyTVar', readTChan)
import Control.Exception (Exception (displayException), handle, throwIO, try)
import Control.Monad (forM, forever)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Void (Void)
import Heos.Command.Heos (Command (..))
import Heos.Connection.Heos (sendCommand, sendEventCommand)
import Heos.Connection.Types (ConnectionProps (..), HeosConnection (..))
import Heos.Device.Parameters (HeosConnectionParams (..))
import Heos.Envelope.Heos (HeosEvent (..))
import Heos.Error (CommandError (..), ConnectionError (..))
import Heos.Logger
import Heos.ToParam (fromParam)
import Heos.Types
import Heos.Url (lookupParam, renderUrlParams)
import Text.Read (readMaybe)

-- | Everything known about the device, in one cell; 'eventTracker' keeps it current.
data DeviceState = DeviceState
  { catalogue :: Catalogue
  , live :: LiveState
  }

-- | What the device is: read at start-up, re-read on sources_changed and user_changed.
data Catalogue = Catalogue
  { player :: Player
  , players :: [Player]
  , sources :: [MusicSource]
  , criteria :: Map SourceId [SearchCriterion]
  , account :: Maybe Account
  }

-- | What the device is doing: read at start-up, updated from player events.
data LiveState = LiveState
  { nowPlaying :: Maybe Track
  , volume :: Int
  , muted :: OnOff -- separate from the volume: muted, the level is kept
  , playState :: PlayState
  }

initialize :: HeosConnection -> IO DeviceState
initialize conn = do
  _ <- sendEventCommand conn (RegisterForChangeEvents Off)
  catalogue <- getCatalogue conn
  live <- getLiveState conn
  _ <- sendEventCommand conn (RegisterForChangeEvents On)
  pure $ DeviceState{catalogue, live}

getCatalogue :: HeosConnection -> IO Catalogue
getCatalogue conn = do
  account <- sendCommand conn AccountCheck >>= maybe (signIn conn) (pure . Just)
  players <- sendCommand conn GetPlayers
  player <- maybe (throwIO NoPlayers) pure $ find ((== conn.pid) . (.pid)) players
  sources <- sendCommand conn GetMusicSources
  criteria <- Map.fromList <$> forM sources (\ms -> (ms.sid,) <$> sendCommand conn (GetSearchCriteria ms.sid))
  pure Catalogue{sources, players, criteria, account, player}

getLiveState :: HeosConnection -> IO LiveState
getLiveState conn = do
  nowPlaying <- query (GetNowPlayingMedia conn.pid)
  volume <- query (GetVolume conn.pid)
  muted <- query (GetMute conn.pid)
  playState <- query (GetPlayState conn.pid)
  pure LiveState{nowPlaying, volume, muted, playState}
 where
  query :: Command a -> IO a
  query = sendCommand conn

signIn :: HeosConnection -> IO (Maybe Account)
signIn conn = case account of
  Nothing -> pure Nothing
  Just creds ->
    try (sendCommand conn (AccountSignIn creds)) >>= \case
      Right acc -> acc <$ logAt Info ("Signed in as " <> maybe "?" (\(Account name) -> T.unpack name) acc)
      Left (Refused eid msg) -> Nothing <$ logAt Warn ("Sign-in refused: " <> show (eid, msg) <> ", streaming is off")
      Left other -> throwIO other
 where
  logAt = (loggerOf conn).logAt
  account = conn.props.params.account

eventTracker :: TChan HeosEvent -> TVar DeviceState -> HeosConnection -> IO Void
eventTracker chan state conn =
  forever $
    atomically (readTChan chan) >>= \event@(HeosEvent name p) -> case name of
      "player_volume_changed" -> do
        noted event
        readable "level" (lookupParam "level" p >>= readMaybe . T.unpack) $ \volume -> update $ \s -> s{live = s.live{volume}}
        readable "mute" (lookupParam "mute" p >>= fromParam) $ \muted -> update $ \s -> s{live = s.live{muted}}
      "player_state_changed" -> do
        noted event
        readable "state" (lookupParam "state" p >>= fromParam) $ \playState -> update $ \s -> s{live = s.live{playState}}
      "player_now_playing_changed" -> do
        noted event
        handle (skipped "Now playing") $ do
          nowPlaying <- sendCommand conn (GetNowPlayingMedia conn.pid)
          update $ \s -> s{live = s.live{nowPlaying}}
      "player_now_playing_progress" -> pure ()
      "user_changed" -> noted event >> refreshCatalogue
      "sources_changed" -> noted event >> refreshCatalogue
      _ -> noted event
 where
  logAt = (loggerOf conn).logAt
  update = atomically . modifyTVar' state
  -- Every event but progress: that one comes every second and would bury the rest.
  noted (HeosEvent name p) = logAt Debug ("Event " <> T.unpack name <> " " <> T.unpack (renderUrlParams p))

  -- A value the tracker cannot read is not a reason to guess: the state
  -- keeps the old one, and the log says why it did not change.
  readable :: String -> Maybe a -> (a -> IO ()) -> IO ()
  readable what value act = maybe (logAt Warn ("Event without a readable " <> what <> ", the state is kept")) act value

  skipped :: String -> CommandError -> IO ()
  skipped what e = logAt Warn (what <> ": " <> displayException e)

  -- A failed re-read keeps the old catalogue; the link is not dropped for it.
  refreshCatalogue =
    handle (skipped "Catalogue") $
      getCatalogue conn >>= \catalogue -> update $ \s -> s{catalogue}
