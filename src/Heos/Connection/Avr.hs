module Heos.Connection.Avr (
  AvrConnection,
  AvrEnv (..),
  answerOf,
  runAvr,
  sendAvrCommand,
  withAvr,
) where

import Control.Concurrent qualified as CC
import Control.Concurrent.Async qualified as A
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Ex
import Control.Monad.Reader (MonadReader, ReaderT (runReaderT), ask, asks)
import Data.ByteString (ByteString)
import Data.Void (Void, absurd)
import Heos.Command.Avr (AvrCommand (..), renderAvrCommand)
import Heos.Connection.Framing (readLines)
import Heos.Device.Parameters (AvrParams (..))
import Heos.Envelope.Avr (AvrResponse (..), decodeAvrLine)
import Heos.Error (AvrError (..), ConnectionError (ConnectionLost))
import Heos.Logger (HasLogger (..), Logger (..), Severity (..), loggedDebug)
import Heos.Time (toMicros)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as BS
import UnliftIO qualified as U

-- | What ends a line on the telnet wire.
lineEnd :: ByteString
lineEnd = "\r"

-- | An open telnet line: the socket, the lines the reader hands out,
--   whether the reader is still running, and a lock so that only one
--   command is in flight at a time.
data AvrEnv = AvrEnv
  { socket :: S.Socket
  , linesChannel :: STM.TChan AvrResponse
  , alive :: STM.TVar Bool
  , lock :: CC.MVar ()
  , params :: AvrParams
  }

instance HasLogger AvrEnv where
  loggerOf env = loggerOf env.params

newtype AvrConnection a = AvrConnection {unAvrConnection :: ReaderT AvrEnv IO a} deriving (Functor, Applicative, Monad, U.MonadIO, U.MonadUnliftIO, MonadReader AvrEnv)

-- | Connect a socket to the amplifier's telnet port and close it when
--   the action ends. A refused connect is logged and gives 'Nothing'.
withAvrSocket :: AvrParams -> S.HostAddress -> (Maybe S.Socket -> IO a) -> IO a
withAvrSocket params hostAddr act = Ex.bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \sock ->
  Ex.try @Ex.IOException (S.connect sock sockAddr) >>= \case
    Left e -> logAvrError e >> act Nothing
    Right () -> logAvrConnected >> act (Just sock)
 where
  sockAddr = S.SockAddrInet params.port hostAddr
  logAt = (loggerOf params).logAt
  logAvrConnected = logAt Info $ "AVR: connected to " <> show sockAddr
  logAvrError e = logAt Warn $ "AVR: cannot connect to " <> show sockAddr <> ": " <> Ex.displayException e

-- | Open the telnet line and run the action over it, with the reader
--   beside it. 'Nothing' when the port refuses. If the reader dies, the
--   action is cancelled and its error comes out of here.
withAvr :: Maybe AvrParams -> S.HostAddress -> (Maybe AvrEnv -> IO a) -> IO a
withAvr Nothing _ act = act Nothing
withAvr (Just params) hostAddr act = withAvrSocket params hostAddr $ \case
  Nothing -> act Nothing
  Just socket -> do
    linesChannel <- STM.newBroadcastTChanIO
    alive <- STM.newTVarIO True
    lock <- CC.newMVar ()
    let env = AvrEnv{socket, linesChannel, alive, lock, params}
    A.race (runAvr env avrReader) (act (Just env)) >>= either absurd pure

runAvr :: AvrEnv -> AvrConnection a -> IO a
runAvr env m = runReaderT m.unAvrConnection env

-- | The only thread that reads the socket. Cuts the stream into lines
--   and broadcasts each one. On hang-up it marks the line dead and
--   throws 'ConnectionLost'.
avrReader :: AvrConnection Void
avrReader = withErrHandle `U.finally` failAll
 where
  withErrHandle = do
    AvrEnv{socket, linesChannel, params = AvrParams{chunkLength, maxLineLength}} <- ask
    U.handle @_ @U.IOException (const $ U.throwIO ConnectionLost) $ readLines lineEnd chunkLength maxLineLength socket $ \bs -> U.atomically $ U.writeTChan linesChannel (decodeAvrLine bs)
  failAll = asks (.alive) >>= U.atomically . (`U.writeTVar` False)

-- | Send a command and wait for its answer, skipping events. Throws
--   'AvrNoReply' on timeout and 'ConnectionLost' if the line drops.
sendAvrCommand :: AvrCommand a -> AvrConnection a
sendAvrCommand cmd = do
  lock <- asks (.lock)
  U.handle @_ @U.IOException (const $ U.throwIO ConnectionLost) $ U.withMVar lock $ \_ ->
    loggedDebug ("AVR " <> show cmd) $ do
      AvrEnv{linesChannel, socket, params} <- ask
      linesChan <- U.atomically $ U.dupTChan linesChannel
      U.liftIO $ BS.sendAll socket (renderAvrCommand cmd)
      U.timeout (toMicros params.requestTimeout) (awaitAnswer linesChan) >>= maybe (U.throwIO AvrNoReply) pure
 where
  awaitAnswer linesChan = do
    alive <- asks (.alive)
    next <-
      U.atomically $
        (Just <$> STM.readTChan linesChan) `STM.orElse` (STM.readTVar alive >>= STM.check . not >> pure Nothing)
    case next of
      Nothing -> U.throwIO ConnectionLost
      Just res -> maybe (awaitAnswer linesChan) pure (answerOf cmd res)

-- | Whether this line answers this command, and with what.
answerOf :: AvrCommand a -> AvrResponse -> Maybe a
answerOf GetPower (PowerStatus pw) = Just pw
answerOf (SetPower _) (PowerStatus _) = Just () -- устройство эхом шлёт PWON / PWSTANDBY
answerOf _ _ = Nothing
