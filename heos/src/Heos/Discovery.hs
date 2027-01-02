-- |
-- Module      : Heos.Discovery
-- Description : Finding HEOS devices on the local network
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- HEOS devices answer an SSDP search. No system service is needed for
-- it: the search is one UDP datagram to a multicast group.
module Heos.Discovery (
  discover,
  DiscoveryError (..),

  -- * The steps of the search
  Datagram,
  DiscoveryResult,
  mSearchData,
  collect,
  filterDatagrams,
) where

import Control.Exception (bracket, catch, throwIO)
import Control.Monad (forever)
import Data.ByteString.Char8 qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty, nub)
import Data.Maybe (mapMaybe)
import Heos.Error (DiscoveryError (..))
import Heos.Socket (recvFrom)
import Network.Socket (
  Family (AF_INET),
  HostAddress,
  SockAddr (SockAddrInet),
  Socket,
  SocketType (Datagram),
  close,
  defaultProtocol,
  socket,
  tupleToHostAddress,
 )
import Network.Socket.ByteString (sendAllTo)
import System.Timeout (timeout)

-- | The addresses of the HEOS devices found, or why there are none.
type DiscoveryResult = Either DiscoveryError (NonEmpty HostAddress)

-- | One answer to the search: its text and who sent it.
type Datagram = (BS.ByteString, SockAddr)

multicastAddr :: SockAddr
multicastAddr = SockAddrInet 1900 (tupleToHostAddress (239, 255, 255, 250))

searchDelay :: Int
searchDelay = 1

heosDeviceType :: BS.ByteString
heosDeviceType = "urn:schemas-denon-com:device:ACT-Denon:1"

-- | The search request: one SSDP datagram asking for HEOS devices.
mSearchData :: BS.ByteString
mSearchData =
  BS.intercalate
    "\r\n"
    [ "M-SEARCH * HTTP/1.1"
    , "HOST: " <> bsShow multicastAddr
    , "MAN: \"ssdp:discover\""
    , "MX: " <> bsShow searchDelay
    , "ST: " <> heosDeviceType
    , ""
    , ""
    ]
 where
  bsShow val = BS.pack (show val)

-- | Find the HEOS devices on the local network. Takes about a second.
--   Throws 'DiscoveryError' when there are none.
discover :: IO (NonEmpty HostAddress)
discover =
  bracket open close handleSocket `catch` (throwIO . SocketFailure) >>= either throwIO pure . filterDatagrams
 where
  open = socket AF_INET Datagram defaultProtocol
  handleSocket sock = sendAllTo sock mSearchData multicastAddr >> collect sock

-- | Pick the HEOS devices out of the answers, each address once.
filterDatagrams :: [Datagram] -> DiscoveryResult
filterDatagrams datagrams = case (mbResults, nonEmpty others) of
  (Just res, _) -> Right . nub $ res
  (Nothing, Just nonHeos) -> Left $ NoHeosDevice (snd <$> nonHeos)
  (Nothing, Nothing) -> Left NoResponse
 where
  (heos, others) = partition isHeos datagrams
  isHeos (msg, _) = heosDeviceType `BS.isInfixOf` msg
  mbResults = nonEmpty . mapMaybe go $ heos
  go (_, SockAddrInet _ ipV4Addr) = Just ipV4Addr
  go _ = Nothing

-- | Every answer that arrives on the socket until the search time is
--   over.
collect :: Socket -> IO [Datagram]
collect sock = do
  acc <- newIORef []
  _ <- timeout delay . forever . go $ acc
  readIORef acc
 where
  delay = searchDelay * 1000000 + 100000
  bufferSize = 4096
  go acc = recvFrom sock bufferSize >>= modifyIORef' acc . (:)
