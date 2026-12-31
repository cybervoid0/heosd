-- |
-- Module      : Heos.Connection.Avr
-- Description : The receiver's control line
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The connection to the receiver's own control port (telnet), used for
-- what HEOS cannot do: power.
module Heos.Connection.Avr (
  withAvr,
  sendAvrCommand,
  answerOf,
  parseAddress,
) where

import Control.Concurrent qualified as CC
import Control.Concurrent.Async qualified as A
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Ex
import Control.Monad.Reader (ask, asks)
import Data.ByteString (ByteString)
import Data.IP (IPv4, toHostAddress)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void, absurd)
import Heos.App (runApp)
import Heos.Command.Avr (AvrCommand (..), renderAvrCommand)
import Heos.Connection.Avr.Types (AvrEnv (..), AvrM)
import Heos.Connection.Framing (readLines)
import Heos.Device.Parameters (AvrParams (..))
import Heos.Envelope.Avr (AvrResponse (..), decodeAvrLine)
import Heos.Error (AvrError (..), ConnectionError (ConnectionLost))
import Heos.Logger (HasLogger (..), Logger (..), Severity (..), loggedDebug)
import Heos.Time (toMicros)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as BS
import Text.Read (readMaybe)
import UnliftIO qualified as U

-- What ends a line on the control line.
lineEnd :: ByteString
lineEnd = "\r"

-- A socket connected to the control port, closed when the action ends;
-- Nothing when the port cannot be reached.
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

-- | Open the control line to this address, run the action with it, and
--   close it afterwards. The action gets 'Nothing' when no parameters
--   are given or the port cannot be reached. Throws 'ConnectionLost'
--   when the line drops while the action runs.
withAvr :: Maybe AvrParams -> S.HostAddress -> (Maybe AvrEnv -> IO a) -> IO a
withAvr Nothing _ act = act Nothing
withAvr (Just params) hostAddr act = withAvrSocket params hostAddr $ \case
  Nothing -> act Nothing
  Just socket -> do
    linesChannel <- STM.newBroadcastTChanIO
    alive <- STM.newTVarIO True
    lock <- CC.newMVar ()
    let env = AvrEnv{socket, linesChannel, alive, lock, params}
    A.race (runApp env avrReader) (act (Just env)) >>= either absurd pure

-- Reads the socket and hands out every line; throws ConnectionLost when
-- the line drops.
avrReader :: AvrM Void
avrReader = withErrHandle `U.finally` failAll
 where
  withErrHandle = do
    AvrEnv{socket, linesChannel, params = AvrParams{chunkLength, maxLineLength}} <- ask
    U.handle @_ @U.IOException (const $ U.throwIO ConnectionLost) $ readLines lineEnd chunkLength maxLineLength socket $ \bs -> U.atomically $ U.writeTChan linesChannel (decodeAvrLine bs)
  failAll = asks (.alive) >>= U.atomically . (`U.writeTVar` False)

-- | Send a command and wait for its answer. Throws 'AvrNoReply' when
--   none comes in time, and 'ConnectionLost' when the line drops.
sendAvrCommand :: AvrCommand a -> AvrM a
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

-- | The answer to this command, if this line is one.
answerOf :: AvrCommand a -> AvrResponse -> Maybe a
answerOf GetPower (PowerStatus pw) = Just pw
answerOf (SetPower expected) (PowerStatus actual)
  | expected == actual = Just ()
answerOf _ _ = Nothing

-- | An address out of its text. @"192.168.1.20"@ gives the address a
--   socket can connect to; @"kitchen"@ and @"300.1.1.1"@ give 'Nothing'.
parseAddress :: Text -> Maybe S.HostAddress
parseAddress = fmap toHostAddress . readMaybe @IPv4 . T.unpack
