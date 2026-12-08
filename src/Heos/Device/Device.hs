module Heos.Device.Device (
  Device (..),
  withSupervised,
  reconnecting,
) where

import Control.Arrow ((>>>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (Exception (displayException), finally, throwIO, try)
import Control.Monad (forever)
import Control.Monad.Catch (Handler (..))
import Control.Retry (recovering)
import Data.Bool (bool)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Void (absurd)
import Heos.Connection.Avr (AvrConnection, withAvr)
import Heos.Connection.Heos (subscribe, withConnection)
import Heos.Connection.Types (ConnectionProps (..), ConnectionSockets (..), HeosConnection (..))
import Heos.Device.Parameters (DeviceParams (..), HeosConnectionParams (..))
import Heos.Device.State (Catalogue (..), DeviceState (..), eventTracker, initialize)
import Heos.Discovery (discover)
import Heos.Error (CommandError, ConnectionError (..), DiscoveryError)
import Heos.Logger
import Heos.Time (toMicros)
import Heos.Types
import Network.Socket (HostAddress, PortNumber, SockAddr (..))
import System.Timeout (timeout)

data Device = Device
  { heos :: HeosConnection
  , avr :: Maybe AvrConnection
  , state :: TVar DeviceState
  }

data Link = Down | Up Device

type ShouldRetry e = (Exception e) => e -> IO Bool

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
    let logAt = (loggerOf params).logAt
        numDevs = NE.length hosts
        port = params.heos.port
        addr = showAddr port host
    case numDevs of
      1 -> logAt Info $ "Found HEOS device: " <> addr
      n -> logAt Warn $ "Found " <> show n <> " HEOS devices, taking " <> show addr

reconnecting :: DeviceParams -> IO HostAddress -> (Device -> IO a) -> IO a
reconnecting params findAddr act = go
 where
  logAt = (loggerOf params).logAt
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
    hostAddr = conn.sockets.address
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

showAddr :: PortNumber -> HostAddress -> String
showAddr port hostAddr = show (SockAddrInet port hostAddr)
