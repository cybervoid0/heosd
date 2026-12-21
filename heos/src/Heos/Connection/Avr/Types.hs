-- |
-- Module      : Heos.Connection.Avr.Types
-- Description : The environment of the control line
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- What an open control line (telnet) consists of.
module Heos.Connection.Avr.Types (AvrEnv (..), AvrM) where

import Control.Concurrent (MVar)
import Control.Concurrent.STM (TChan, TVar)
import Heos.App (App)
import Heos.Device.Parameters (AvrParams)
import Heos.Envelope.Avr (AvrResponse)
import Heos.Logger (HasLogger (..))
import Network.Socket (Socket)

-- | An open control line.
data AvrEnv = AvrEnv
  { socket :: Socket
  , linesChannel :: TChan AvrResponse
  -- ^ Every line the receiver sends.
  , alive :: TVar Bool
  -- ^ 'False' once the line has dropped.
  , lock :: MVar ()
  -- ^ Held while a command waits for its answer: one at a time.
  , params :: AvrParams
  }

instance HasLogger AvrEnv where
  loggerOf env = loggerOf env.params

-- | An action on an open control line.
type AvrM = App AvrEnv
