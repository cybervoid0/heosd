module Heos.Device (
  Device (..),
  Catalogue (..),
  LiveState (..),
  DeviceState (..),
  withDevice,
  searchable,
  reconnecting,
  initialize,
  eventTracker,
  withSupervised,
) where

import Control.Arrow ((>>>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.STM (TChan, TVar, atomically, modifyTVar', newTVarIO, readTChan, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (Exception (displayException), finally, handle, throwIO, try)
import Control.Monad (forM, forever)
import Control.Monad.Catch (Handler (..))
import Control.Retry (recovering)
import Data.Bool (bool)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (find)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Void (Void, absurd)
import Heos.Command.Heos (Command (..))
import Heos.Connection (AvrConnection, ConnectionProps (..), ConnectionSockets (..), HeosConnection (..), HeosConnectionParams (..), getAddr, sendCommand, sendOn, subscribe, withAvr, withConnection)
import Heos.Discovery (discover)
import Heos.Envelope.Heos (HeosEvent (HeosEvent))
import Heos.Error (CommandError (..), ConnectionError (NoPlayers, Unavailable), DiscoveryError)
import Heos.Logger (Logger (..), Severity (..), logAt)
import Heos.Parameters (DeviceParams (..))
import Heos.Time (toMicros)
import Heos.Types
import Heos.Url (lookupParam, renderUrlParams)
import Network.Socket (HostAddress, PortNumber, SockAddr (SockAddrInet))
import System.Timeout (timeout)
import Text.Read (readMaybe)

data Device = Device
  { heos :: HeosConnection
  , avr :: Maybe AvrConnection
  , state :: TVar DeviceState
  }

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

searchable :: SearchKind -> Catalogue -> [SourceId]
searchable kind cat =
  [ s.sid
  | s <- cat.sources
  , s.available
  , isJust s.serviceUsername
  , isJust (Map.lookup s.sid cat.criteria >>= criterionFor kind)
  ]

data Link = Down | Up Device

withSupervised :: DeviceParams -> (IO Device -> IO a) -> IO a
withSupervised params server = do
  link <- newTVarIO Down
  -- prepares supervisor action
  let supervise = withDevice params $ \dev -> (atomically (writeTVar link (Up dev)) >> forever (threadDelay maxBound)) `finally` atomically (writeTVar link Down)
      -- tries getting device from the box, and repeats if it's DOWN
      getDev =
        atomically $
          readTVar link >>= \case
            Up dev -> pure dev
            Down -> retry
      -- action limiting the device search time
      getDevTimeLimited = timeout ms getDev >>= maybe (throwIO Unavailable) pure
  -- concurrently runs the supervisor and the server
  race supervise (server getDevTimeLimited) >>= either absurd pure
 where
  ms = toMicros params.heos.commandTimeout

withDevice :: DeviceParams -> (Device -> IO a) -> IO a
withDevice params = reconnecting params findAddr
 where
  findAddr = do
    hosts <- discover
    let host = NE.head hosts
    logHosts hosts host
    pure host
  logHosts hosts host = do
    let logAt = params.heos.logger.logAt
        numDevs = NE.length hosts
        port = params.heos.port
        addr = showAddr port host
    case numDevs of
      1 -> logAt Info $ "Found HEOS device: " <> addr
      n -> logAt Warn $ "Found " <> show n <> " HEOS devices, taking " <> show addr

type ShouldRetry e = (Exception e) => e -> IO Bool

reconnecting :: DeviceParams -> IO HostAddress -> (Device -> IO a) -> IO a
reconnecting params findAddr act = go
 where
  logAt = params.heos.logger.logAt
  reconErrLog e = logAt Warn ("Link dropped: " <> displayException e)
  go = do
    established <- newIORef False
    let onRecover _ = maybe findAddr pure params.heos.address >>= withConnection params.heos (deviceInit established)
    res <- try @ConnectionError $ recovering params.heos.retryPolicy (handlers established) onRecover
    either (reconErrLog >>> (>> go)) pure res

  handlers ioRef =
    let logReconnect :: ShouldRetry e
        logReconnect e = True <$ logAt Warn ("Reconnect: " <> displayException e)
        checkAndLogError :: ShouldRetry e
        checkAndLogError e = readIORef ioRef >>= bool (logReconnect e) (pure False)
     in [ const . Handler $ logReconnect @DiscoveryError
        , const . Handler $ checkAndLogError @ConnectionError
        , const . Handler $ checkAndLogError @CommandError
        ]

  deviceInit established conn = withAvr params.avr hostAddr $ \avrConn -> do
    chan <- subscribe conn
    state <- initialize conn >>= newTVarIO
    let dev = Device{heos = conn, avr = avrConn, state}
    initLog dev
    writeIORef established True
    let concurrent = race (eventTracker chan state conn) (act dev) >>= either absurd pure
        finalLog = readTVarIO state >>= exitLog
    concurrent `finally` finalLog
   where
    hostAddr = getAddr conn
    exitLog st = logAt Info ("Disconnected from " <> showAddr conn.props.params.port hostAddr <> ": " <> T.unpack st.catalogue.player.model)
    initLog dev = do
      st <- readTVarIO dev.state
      let port = conn.props.params.port
          address = showAddr port hostAddr
          player = st.catalogue.player
          playerInfo = T.unpack player.model <> ", firmware " <> T.unpack player.version
          numSources = length st.catalogue.sources
          sourcesInfo = show numSources <> " source" <> (if numSources > 1 then "s" else "")
          signedIn = maybe "not signed in" (\(Account acc) -> "signed in as " <> T.unpack acc) st.catalogue.account
      logAt Info $ "Connected to " <> address <> ": " <> playerInfo <> ", " <> sourcesInfo <> ", " <> signedIn

eventTracker :: TChan HeosEvent -> TVar DeviceState -> HeosConnection -> IO Void
eventTracker chan state conn =
  forever $
    atomically (readTChan chan) >>= \event@(HeosEvent name p) -> case name of
      "player_volume_changed" -> do
        noted event
        readable "level" (lookupParam "level" p >>= readMaybe . T.unpack) $ \volume -> update $ \s -> s{live = s.live{volume}}
        readable "mute" (lookupParam "mute" p >>= parseOnOff) $ \muted -> update $ \s -> s{live = s.live{muted}}
      "player_state_changed" -> do
        noted event
        readable "state" (lookupParam "state" p >>= parsePlayState) $ \playState -> update $ \s -> s{live = s.live{playState}}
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
  logAt = conn.props.params.logger.logAt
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

initialize :: HeosConnection -> IO DeviceState
initialize conn = do
  _ <- subscribeCmd (RegisterForChangeEvents Off)
  catalogue <- getCatalogue conn
  live <- getLiveState conn
  _ <- subscribeCmd (RegisterForChangeEvents On)
  pure $ DeviceState{catalogue, live}
 where
  subscribeCmd = sendOn conn.sockets.events conn.props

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
  logAt = conn.props.params.logger.logAt
  account = conn.props.params.account

showAddr :: PortNumber -> HostAddress -> String
showAddr port hostAddr = show (SockAddrInet port hostAddr)