-- | A stand-in for the amplifier's telnet side: ASCII lines ending in
--   "\r", no sequence numbers. It listens on the loopback interface on a
--   port picked by the OS, and the daemon reaches it through 'withAvr', the
--   same way it reaches the real one.
module Heos.FakeAmp (
  Script,
  replying,
  replyingWith,
  poweredAmp,
  statefulAmp,
  statusLine,
  withAmp,
  withAmpLoggingTo,
  ampParams,
) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Heos.Connection.Avr (AvrConnection, withAvr)
import Heos.Device.Parameters (AvrConnectionParams (..))
import Heos.FakeDevice (loopback)
import Heos.Logger (Logger)
import Heos.Time (Seconds (..))
import Heos.Types (OnOff (..))
import Network.Socket (
  Family (AF_INET),
  PortNumber,
  SockAddr (SockAddrInet),
  Socket,
  SocketOption (ReuseAddr),
  SocketType (Stream),
  accept,
  bind,
  close,
  defaultPort,
  defaultProtocol,
  getSocketName,
  listen,
  setSocketOption,
  socket,
 )
import Network.Socket.ByteString (recv, sendAll)

-- Short enough to fail a test rather than hang it; the device answers at
-- once when it answers at all.
ampParams :: PortNumber -> AvrConnectionParams
ampParams port = AvrConnectionParams{port, requestTimeout = Seconds 0.2, maxLineLength = 1024, chunkLength = 256, logger = mempty}

-- What the amplifier does with its end of the socket once the daemon has
-- connected. Gets the log to record what the daemon sent.
type Script = TVar [ByteString] -> Socket -> IO ()

-- Answer each command line with what the function returns; an empty
-- answer is silence. Runs until the daemon hangs up.
replyingWith :: (ByteString -> IO ByteString) -> Script
replyingWith reply seen sock = go ""
 where
  go rest = do
    chunk <- recv sock 1024
    unless (BS.null chunk) $ do
      let pieces = BC.split '\r' (rest <> chunk)
      forM_ (init pieces) $ \line -> do
        atomically $ modifyTVar' seen (line :)
        answer <- reply line
        unless (BS.null answer) $ sendAll sock answer
      go (last pieces)

replying :: (ByteString -> ByteString) -> Script
replying reply = replyingWith (pure . reply)

-- The amplifier as the daemon finds it when the power state is `pw`:
-- answers the question and echoes a change of state. Stateless: the
-- question is always answered with `pw`.
poweredAmp :: OnOff -> ByteString -> ByteString
poweredAmp pw = \case
  "PW?" -> statusLine pw
  "PWON" -> statusLine On
  "PWSTANDBY" -> statusLine Off
  _ -> ""

statusLine :: OnOff -> ByteString
statusLine On = "PWON\r"
statusLine Off = "PWSTANDBY\r"

-- The same amplifier, but it remembers the state it was switched to.
statefulAmp :: OnOff -> IO (ByteString -> IO ByteString)
statefulAmp initial = do
  power <- newTVarIO initial
  pure $ \case
    "PW?" -> statusLine <$> readTVarIO power
    "PWON" -> statusLine On <$ atomically (writeTVar power On)
    "PWSTANDBY" -> statusLine Off <$ atomically (writeTVar power Off)
    _ -> pure ""

-- An amplifier on the loopback interface, port picked by the OS. Runs the
-- script on the accepted socket and the action over 'withAvr' to it.
-- Returns the action's result and the lines the amplifier received.
withAmp :: Script -> (AvrConnection -> IO a) -> IO (a, [ByteString])
withAmp = withAmpLoggingTo mempty

-- 'withAmp' with the connection writing its log to this logger.
withAmpLoggingTo :: Logger -> Script -> (AvrConnection -> IO a) -> IO (a, [ByteString])
withAmpLoggingTo spy script act = bracket (socket AF_INET Stream defaultProtocol) close $ \srv -> do
  setSocketOption srv ReuseAddr 1
  bind srv (SockAddrInet defaultPort loopback)
  listen srv 1
  port <- portOf <$> getSocketName srv
  seen <- newTVarIO []
  withAsync (bracket (fst <$> accept srv) close (script seen)) $ \amp -> do
    result <- withAvr (Just (ampParams port){logger = spy}) loopback (maybe (fail "the telnet line did not open") act)
    wait amp
    sent <- reverse <$> readTVarIO seen
    pure (result, sent)
 where
  portOf (SockAddrInet port _) = port
  portOf other = error ("not an IPv4 address: " <> show other)
