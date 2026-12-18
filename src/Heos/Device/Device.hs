module Heos.Device.Device (
  withSupervised,
  reconnecting,
) where

import Control.Arrow ((>>>))
import Control.Concurrent qualified as CC
import Control.Concurrent.Async qualified as A
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Ex
import Control.Monad (forever)
import Control.Monad.Catch (Handler (..))
import Control.Monad.Reader (MonadReader (ask), asks)
import Control.Retry (recovering)
import Data.Bool (bool)
import Data.Functor ((<&>))
import Data.IORef (IORef, newIORef, readIORef)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Void (absurd)
import Heos.App (runApp)
import Heos.Connection.Avr.Avr (withAvr)
import Heos.Connection.Heos.Heos (subscribe, withConnection)
import Heos.Connection.Heos.Types (HeosConnection, HeosEnv (..), HeosSockets (..))
import Heos.Device.Parameters (DeviceParams (..), HeosParams (..))
import Heos.Device.State (eventTracker, initialize)
import Heos.Device.Types (Catalogue (..), DeviceEnv (..), DeviceM, DeviceState (..))
import Heos.Discovery (discover)
import Heos.Error (CommandError, ConnectionError (..), DiscoveryError)
import Heos.Logger (HasLogger (..), Logger (..), Severity (..), logMsg)
import Heos.Time (toMicros)
import Heos.Types (Account (..), Player (..))
import Network.Socket qualified as S
import System.Timeout qualified as TO
import UnliftIO (finally, liftIO, newTVarIO, race, readTVarIO, writeIORef)

data Link = Down | Up DeviceEnv

type ShouldRetry e = (Ex.Exception e) => e -> IO Bool

withSupervised :: DeviceParams -> (IO DeviceEnv -> IO a) -> IO a
withSupervised params server = do
  link <- STM.newTVarIO Down
  -- prepares supervisor action
  let supervise = withDevice params $ \dev -> (STM.atomically (STM.writeTVar link (Up dev)) >> forever (CC.threadDelay maxBound)) `Ex.finally` STM.atomically (STM.writeTVar link Down)
      -- tries getting device from the box, and repeats if it's DOWN
      getDev =
        STM.atomically $
          STM.readTVar link >>= \case
            Up dev -> pure dev
            Down -> STM.retry
      -- action limiting the device search time
      getDevTimeLimited = TO.timeout ms getDev >>= maybe (Ex.throwIO Unavailable) pure
  -- concurrently runs the supervisor and the server
  A.race supervise (server getDevTimeLimited) >>= either absurd pure
 where
  ms = toMicros params.heos.commandTimeout

withDevice :: DeviceParams -> (DeviceEnv -> IO a) -> IO a
withDevice params = reconnecting params findAddr
 where
  findAddr = do
    hosts <- discover
    let host = NE.head hosts
    _ <- logHosts hosts host
    pure host
  logHosts hosts host = do
    let logAt = (loggerOf params).logAt
        numDevs = NE.length hosts
        port = params.heos.port
        addr = showAddr port host
    case numDevs of
      1 -> logAt Info $ "Found HEOS device: " <> addr
      n -> logAt Warn $ "Found " <> show n <> " HEOS devices, taking " <> show addr

reconnecting :: DeviceParams -> IO S.HostAddress -> (DeviceEnv -> IO a) -> IO a
reconnecting params findAddr act = go
 where
  logAt = (loggerOf params).logAt
  reconErrLog e = logAt Warn ("Link dropped: " <> Ex.displayException e)
  go = do
    established <- newIORef False
    let onRecover _ = maybe findAddr pure params.heos.address >>= withConnection params.heos (deviceInit params established act)
    res <- Ex.try @ConnectionError $ recovering params.heos.retryPolicy (handlers established) onRecover
    either (reconErrLog >>> (>> go)) pure res

  handlers ioRef =
    let logReconnect :: ShouldRetry e
        logReconnect e = True <$ logAt Warn ("Reconnect: " <> Ex.displayException e)
        checkAndLogError :: ShouldRetry e
        checkAndLogError e = readIORef ioRef >>= bool (logReconnect e) (pure False)
     in [ const . Handler $ logReconnect @DiscoveryError
        , const . Handler $ checkAndLogError @ConnectionError
        , const . Handler $ checkAndLogError @CommandError
        ]

deviceInit :: DeviceParams -> IORef Bool -> (DeviceEnv -> IO a) -> HeosConnection a
deviceInit params established act = do
  heos <- ask
  liftIO . withAvr params.avr heos.sockets.address $ \avrEnv -> runApp heos $ do
    chan <- subscribe
    state <- initialize >>= newTVarIO
    let devEnv = DeviceEnv{heos, avr = avrEnv, state}
        inDevice = liftIO . runApp devEnv
    inDevice initLog
    writeIORef established True
    (race (eventTracker chan state) (liftIO (act devEnv)) >>= either absurd pure) `finally` inDevice exitLog

initLog :: DeviceM ()
initLog = do
  DeviceEnv{heos, state} <- ask
  st <- readTVarIO state
  let address = showAddr heos.params.port heos.sockets.address
      player = st.catalogue.player
      playerInfo = T.unpack player.model <> ", firmware " <> T.unpack player.version
      numSources = length st.catalogue.sources
      sourcesInfo = show numSources <> " source" <> (if numSources > 1 then "s" else "")
      signedIn = maybe "not signed in" (\(Account acc) -> "signed in as " <> T.unpack acc) st.catalogue.account
  logMsg Info $ "Connected to " <> address <> ": " <> playerInfo <> ", " <> sourcesInfo <> ", " <> signedIn

exitLog :: DeviceM ()
exitLog = do
  heos <- asks (.heos)
  catalogue <- asks (.state) >>= readTVarIO <&> (.catalogue)
  logMsg Info ("Disconnected from " <> showAddr heos.params.port heos.sockets.address <> ": " <> T.unpack catalogue.player.model)

showAddr :: S.PortNumber -> S.HostAddress -> String
showAddr port hostAddr = show (S.SockAddrInet port hostAddr)
