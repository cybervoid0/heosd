module Heos.Connection.Avr.Types (AvrEnv (..), AvrConnection) where

import Control.Concurrent (MVar)
import Control.Concurrent.STM (TChan, TVar)
import Heos.App (App)
import Heos.Device.Parameters (AvrParams)
import Heos.Envelope.Avr (AvrResponse)
import Heos.Logger (HasLogger (..))
import Network.Socket (Socket)

-- | An open telnet line: the socket, the lines the reader hands out,
--   whether the reader is still running, and a lock so that only one
--   command is in flight at a time.
data AvrEnv = AvrEnv
  { socket :: Socket
  , linesChannel :: TChan AvrResponse
  , alive :: TVar Bool
  , lock :: MVar ()
  , params :: AvrParams
  }

instance HasLogger AvrEnv where
  loggerOf env = loggerOf env.params

type AvrConnection = App AvrEnv
