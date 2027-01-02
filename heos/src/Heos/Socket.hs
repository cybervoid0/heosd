-- |
-- Module      : Heos.Socket
-- Description : Waiting on a socket so that the wait can be cut short
-- Copyright   : (c) 2027 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The same calls as in "Network.Socket", under the same names. The
-- difference is on Windows: there the originals wait inside the system,
-- where neither a timeout nor a cancellation reaches them.
--
-- The search for devices listens for a second. On Windows, with the
-- original 'recvFrom', that second ends only when one more datagram
-- comes: on a quiet network, never.
--
-- A wait that was cut short may still take what arrives next, so the socket
-- is good for nothing but closing after it.
module Heos.Socket (
  recv,
  recvFrom,
  connect,
  sendAll,
  interruptibly,
) where

import Control.Concurrent.Async (async, wait)
import Control.Exception (IOException, handle, onException)
import Data.ByteString (ByteString)
import Network.Socket (SockAddr, Socket)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as BS
import System.Info (os)

-- | Receive at most this many bytes; an empty answer means that the other
--   side has closed the connection.
recv :: Socket -> Int -> IO ByteString
recv sock size
  | windows = interruptibly (BS.recv sock size) `onException` hangUp
  | otherwise = BS.recv sock size
 where
  -- Windows resets a connection that is closed while somebody waits on it,
  -- and the device may lose the command sent just before. After a goodbye
  -- it is closed in the usual way.
  hangUp = handle (\(_ :: IOException) -> pure ()) (S.shutdown sock S.ShutdownBoth)

-- | Receive one datagram: its bytes and who sent it.
recvFrom :: Socket -> Int -> IO (ByteString, SockAddr)
recvFrom sock = onWindows . BS.recvFrom sock

-- | Connect to the address.
connect :: Socket -> SockAddr -> IO ()
connect sock = onWindows . S.connect sock

-- | Send all the bytes. Waits when the other side does not read them.
sendAll :: Socket -> ByteString -> IO ()
sendAll sock = onWindows . BS.sendAll sock

-- Elsewhere the originals can be interrupted as they are.
onWindows :: IO a -> IO a
onWindows = if windows then interruptibly else id

windows :: Bool
windows = os == "mingw32"

-- | Run an action that cannot be interrupted, so that waiting for it can.
--   The action runs in a thread of its own. Whoever is cancelled leaves at
--   once, and the action is left behind: for a socket it ends when the
--   socket is closed.
--
-- > timeout 1000000 (interruptibly (accept sock))  -- ends after a second
interruptibly :: IO a -> IO a
interruptibly act = async act >>= wait
