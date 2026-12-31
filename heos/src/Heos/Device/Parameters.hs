-- |
-- Module      : Heos.Device.Parameters
-- Description : What a connection is opened with
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The settings of a connection: ports, timeouts, the retry policy, the
-- account. Start from 'defaultParams' and change what you need.
module Heos.Device.Parameters (
  DeviceParams (..),
  HeosParams (..),
  AvrParams (..),
  defaultParams,
) where

import Control.Retry (RetryPolicyM, capDelay, exponentialBackoff)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Heos.Logger (HasLogger (..), Logger)
import Heos.Time (toMicros)
import Heos.Types.System (Credentials)
import Network.Socket (HostAddress, PortNumber)

-- | The settings of the HEOS connection.
data HeosParams = HeosParams
  { playerName :: Maybe Text
  -- ^ The player to control, by its name in the HEOS app, such as
  --   @Kitchen@, in any letter case. 'Nothing' takes the first one.
  , port :: PortNumber
  -- ^ The HEOS port of the device; 1255.
  , commandTimeout :: NominalDiffTime
  -- ^ How long a command may wait for its reply, and the device for
  --   answering a new connection.
  , maxLineLength :: Int
  -- ^ The longest line, in bytes, the device may send. A longer one
  --   ends the connection.
  , logger :: Logger
  , heartbeatDelay :: NominalDiffTime
  -- ^ The pause between heartbeats.
  , address :: Maybe HostAddress
  -- ^ The address of the device; 'Nothing' searches the network for it.
  , retryPolicy :: RetryPolicyM IO
  -- ^ How long to wait between attempts to connect.
  , account :: Maybe Credentials
  -- ^ The HEOS account to sign in to when the device is signed out.
  }

instance HasLogger HeosParams where
  loggerOf params = params.logger

-- | The settings of the receiver's own control line (telnet), used for
--   power.
data AvrParams = AvrParams
  { port :: PortNumber
  -- ^ The control port of the device; 23.
  , requestTimeout :: NominalDiffTime
  -- ^ How long a command may wait for its answer, and the port for
  --   answering a new connection.
  , reopenDelay :: NominalDiffTime
  -- ^ The pause before a line that did not open is tried again. A line
  --   that held longer than this and then dropped is opened again at once.
  , maxLineLength :: Int
  -- ^ The longest line, in bytes, the device may send.
  , logger :: Logger
  , chunkLength :: Int
  -- ^ How many bytes to read from the socket at a time.
  }

instance HasLogger AvrParams where
  loggerOf params = params.logger

-- | The settings of a device.
data DeviceParams = DeviceParams
  { heos :: HeosParams
  , avr :: Maybe AvrParams
  -- ^ 'Nothing' leaves the control line closed: everything works but
  --   power.
  }

instance HasLogger DeviceParams where
  loggerOf params = loggerOf params.heos

-- | Settings that fit a device on the local network: found by search,
--   standard ports, a reply expected within 5 seconds, reconnect with
--   growing pauses of up to a minute, no account.
defaultParams :: Logger -> DeviceParams
defaultParams logger =
  DeviceParams
    { heos =
        HeosParams
          { playerName = Nothing
          , commandTimeout = 5
          , heartbeatDelay = 30
          , maxLineLength = 1024 * 1024
          , port = 1255
          , address = Nothing
          , retryPolicy = (capDelay . toMicros) 60 $ (exponentialBackoff . toMicros) 1
          , account = Nothing
          , logger
          }
    , avr =
        Just
          AvrParams
            { port = 23
            , requestTimeout = 1
            , reopenDelay = 10
            , logger
            , maxLineLength = 1024
            , chunkLength = 256
            }
    }
