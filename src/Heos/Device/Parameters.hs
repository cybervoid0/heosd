module Heos.Device.Parameters (
  AvrConnectionParams (..),
  DeviceParams (..),
  HeosConnectionParams (..),
  defaultParams,
) where

import Control.Retry (RetryPolicyM, capDelay, exponentialBackoff)
import Heos.Logger (HasLogger (..), Logger)
import Heos.Time (Seconds (..), toMicros)
import Heos.Types.System (Credentials)
import Network.Socket (HostAddress, PortNumber)

-- | What a HEOS connection is opened with.
data HeosConnectionParams = HeosConnectionParams
  { port :: PortNumber
  , commandTimeout :: Seconds
  -- ^ how long a command may wait for its reply
  , maxLineLength :: Int
  -- ^ how many bytes the device may send without a "\r\n" before the link
  , logger :: Logger
  , heartbeatDelay :: Seconds
  -- ^ pause between heartbeats on each socket
  , address :: Maybe HostAddress
  , retryPolicy :: RetryPolicyM IO
  , account :: Maybe Credentials
  }

instance HasLogger HeosConnectionParams where
  loggerOf params = params.logger

-- | What the telnet connection is opened with.
data AvrConnectionParams = AvrConnectionParams
  { port :: PortNumber
  , requestTimeout :: Seconds
  , maxLineLength :: Int
  , logger :: Logger
  , chunkLength :: Int
  }

instance HasLogger AvrConnectionParams where
  loggerOf params = params.logger

data DeviceParams = DeviceParams
  { heos :: HeosConnectionParams
  , avr :: Maybe AvrConnectionParams
  }
instance HasLogger DeviceParams where
  loggerOf params = loggerOf params.heos

defaultParams :: Logger -> DeviceParams
defaultParams logger =
  DeviceParams
    { heos =
        HeosConnectionParams
          { commandTimeout = Seconds 5
          , heartbeatDelay = Seconds 30
          , maxLineLength = 1024 * 1024
          , port = 1255
          , address = Nothing
          , retryPolicy = (capDelay . toMicros) (Seconds 60) $ (exponentialBackoff . toMicros) (Seconds 1)
          , account = Nothing
          , logger
          }
    , avr =
        Just
          AvrConnectionParams
            { port = 23
            , requestTimeout = Seconds 1
            , logger
            , maxLineLength = 1024
            , chunkLength = 256
            }
    }
