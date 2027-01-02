-- |
-- Module      : Heos.Discovery
-- Description : Finding HEOS devices on the local network
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- HEOS devices answer an SSDP search. No system service is needed for
-- it: the search is one UDP datagram to a multicast group, on Windows one
-- from every network card.
module Heos.Discovery (
  discover,
  DiscoveryError (..),

  -- * The steps of the search
  Datagram,
  DiscoveryResult,
  mSearchData,
  searchAddresses,
  collect,
  gather,
  filterDatagrams,
) where

import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (IOException, bracket, throwIO, try)
import Control.Monad (forever)
import Data.ByteString.Char8 qualified as BS
import Data.Either (partitionEithers)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub, partition)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)
import Heos.Error (DiscoveryError (..))
import Heos.Socket (recvFrom)
import Network.Socket (
  AddrInfo (..),
  Family (AF_INET),
  HostAddress,
  SockAddr (SockAddrInet),
  Socket,
  SocketType (Datagram),
  bind,
  close,
  defaultHints,
  defaultPort,
  defaultProtocol,
  getAddrInfo,
  socket,
  tupleToHostAddress,
 )
import Network.Socket.ByteString (sendAllTo)
import System.Info (os)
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
  try searchAddresses
    >>= either (throwIO . SocketFailure) (mapConcurrently (try . searchFrom))
    >>= either throwIO pure . gather
 where
  searchFrom address = bracket (socket AF_INET Datagram defaultProtocol) close $ \sock -> do
    bind sock (SockAddrInet defaultPort address)
    sendAllTo sock mSearchData multicastAddr
    collect sock

-- | The addresses of this computer to search from.
--
--   On Windows, one for each network card: @192.168.1.86@ at home and
--   @172.20.0.1@ of a virtual one. Left to choose the card itself, Windows may
--   send the search nowhere and not say so. The other systems choose well, and
--   get @0.0.0.0@.
searchAddresses :: IO [HostAddress]
searchAddresses
  -- There an empty name means this very computer.
  | os == "mingw32" = nub . mapMaybe (ipv4 . addrAddress) <$> getAddrInfo (Just hints) (Just "") Nothing
  | otherwise = pure [tupleToHostAddress (0, 0, 0, 0)]
 where
  hints = defaultHints{addrFamily = AF_INET, addrSocketType = Datagram}
  ipv4 = \case
    SockAddrInet _ address -> Just address
    _ -> Nothing

-- | The devices found, out of what came to each of the addresses. A card the
--   search could not be sent from, say of a VPN that is off, does not matter
--   as long as there is another one.
gather :: [Either IOException [Datagram]] -> DiscoveryResult
gather searches = case partitionEithers searches of
  (e : _, []) -> Left (SocketFailure e)
  (_, answers) -> filterDatagrams (concat answers)

-- | Pick the HEOS devices out of the answers, each address once.
filterDatagrams :: [Datagram] -> DiscoveryResult
filterDatagrams datagrams = case (mbResults, nonEmpty others) of
  (Just res, _) -> Right . NE.nub $ res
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
