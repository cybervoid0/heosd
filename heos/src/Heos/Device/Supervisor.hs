-- |
-- Module      : Heos.Device.Supervisor
-- Description : Connecting to a device and staying connected
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The entry point of the library: 'withSupervised' finds the device,
-- connects, and connects again whenever the connection drops.
module Heos.Device.Supervisor (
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
import Data.Maybe (isNothing)
import Data.Text qualified as T
import Data.Void (absurd)
import Heos.App (runApp)
import Heos.Command.Heos (Command (GetPlayers))
import Heos.Connection.Avr (parseAddress, withAvr)
import Heos.Connection.Heos (getPlayer, sendCommand, subscribe, withConnection)
import Heos.Connection.Heos.Types (HeosEnv (..), HeosM, HeosSockets (..))
import Heos.Device.Parameters (DeviceParams (..), HeosParams (..))
import Heos.Device.State (eventTracker, initialize)
import Heos.Device.Types (Catalogue (..), DeviceEnv (..), DeviceM, DeviceState (..))
import Heos.Discovery (discover)
import Heos.Error (CommandError, ConnectionError (..), DiscoveryError)
import Heos.Logger (HasLogger (..), Logger (..), Severity (..), logMsg)
import Heos.Time (toMicros)
import Heos.Types (Player (..))
import Network.Socket qualified as S
import System.Timeout qualified as TO
import UnliftIO (finally, liftIO, newMVar, newTVarIO, race, readTVarIO, writeIORef)

-- Whether there is a connection right now.
data Link = Down | Up DeviceEnv

-- Decides whether to try again after this exception.
type ShouldRetry e = (Ex.Exception e) => e -> IO Bool

-- | Connect to a device and keep the connection alive for as long as
--   the given function runs. The device is found on the local network,
--   unless the parameters name its address; when the connection drops
--   it is opened again.
--
--   The function gets an action that returns the current connection.
--   Call it before every use: after a reconnect it returns the new one.
--   It waits for a connection for the time of
--   'Heos.Device.Parameters.commandTimeout' and then throws
--   'Unavailable'.
--
-- > withSupervised (defaultParams logger) $ \getDevice -> do
-- >   device <- getDevice
-- >   runApp device (setVolume 15)
withSupervised :: DeviceParams -> (IO DeviceEnv -> IO a) -> IO a
withSupervised params server = do
  link <- STM.newTVarIO Down
  let supervise = withDevice params $ \dev -> (STM.atomically (STM.writeTVar link (Up dev)) >> forever (CC.threadDelay maxBound)) `Ex.finally` STM.atomically (STM.writeTVar link Down)
      getDev =
        STM.atomically $
          STM.readTVar link >>= \case
            Up dev -> pure dev
            Down -> STM.retry
      getDevTimeLimited = TO.timeout ms getDev >>= maybe (Ex.throwIO Unavailable) pure
  A.race supervise (server getDevTimeLimited) >>= either absurd pure
 where
  ms = toMicros params.heos.commandTimeout

-- reconnecting, with the address found by a search of the network.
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

-- | Run an action on a connected device, and run it again on a new
--   connection each time the connection drops. Takes the parameters, how
--   to find the address when the parameters do not name it, and the
--   action. Attempts to connect follow
--   'Heos.Device.Parameters.retryPolicy'.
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

-- On an open connection: opens the control line, reads the state, keeps
-- it current, and runs the action. The control line goes to the chosen
-- player, which may be another device than the one we are connected to:
-- connected to the bedroom, told to use the kitchen, power is the kitchen's.
-- When the device does not say where the kitchen is, there is no control
-- line: the only address left is the bedroom's.
deviceInit :: DeviceParams -> IORef Bool -> (DeviceEnv -> IO a) -> HeosM a
deviceInit params established act = do
  heos <- ask
  player <- getPlayer
  avrAddress <- maybe (addressOfOnly heos player) (pure . Just) (player.ip >>= parseAddress)
  let controlLine = maybe (withAvr Nothing heos.sockets.address) (withAvr params.avr) avrAddress
  liftIO . controlLine $ \avrEnv -> runApp heos $ do
    chan <- subscribe
    state <- initialize >>= newTVarIO
    queueLock <- newMVar ()
    let devEnv = DeviceEnv{heos, avr = avrEnv, state, queueLock}
        inDevice = liftIO . runApp devEnv
    inDevice initLog
    writeIORef established True
    (race (eventTracker chan state) (liftIO (act devEnv)) >>= either absurd pure) `finally` inDevice exitLog
 where
  -- A player without an address that is the only one is the device we are
  -- connected to.
  addressOfOnly heos player =
    sendCommand GetPlayers >>= \case
      [_] -> pure (Just heos.sockets.address)
      _ | isNothing params.avr -> pure Nothing
      _ -> Nothing <$ logMsg Warn ("No power control: the device does not say the address of " <> T.unpack player.name)

initLog :: DeviceM ()
initLog = do
  DeviceEnv{heos, state} <- ask
  st <- readTVarIO state
  let address = showAddr heos.params.port heos.sockets.address
      player = st.catalogue.player
      playerInfo = T.unpack player.model <> ", firmware " <> T.unpack player.version
      numSources = length st.catalogue.sources
      sourcesInfo = show numSources <> " source" <> (if numSources > 1 then "s" else "")
      signedIn = maybe "not signed in." (const "signed in.") st.catalogue.account
  logMsg Info $ "Connected to " <> address <> ": " <> playerInfo <> ", " <> sourcesInfo <> ", " <> signedIn

exitLog :: DeviceM ()
exitLog = do
  heos <- asks (.heos)
  catalogue <- asks (.state) >>= readTVarIO <&> (.catalogue)
  logMsg Info ("Disconnected from " <> showAddr heos.params.port heos.sockets.address <> ": " <> T.unpack catalogue.player.model)

showAddr :: S.PortNumber -> S.HostAddress -> String
showAddr port hostAddr = show (S.SockAddrInet port hostAddr)
