-- |
-- Module      : Heos.Connection.Avr.Types
-- Description : The environment of the control line
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- What a control line (telnet) consists of.
module Heos.Connection.Avr.Types (AvrEnv (..), AvrM) where

import Control.Concurrent (MVar)
import Control.Concurrent.STM (TChan, TVar)
import Heos.App (App)
import Heos.Device.Parameters (AvrParams)
import Heos.Envelope.Avr (AvrResponse)
import Heos.Logger (HasLogger (..))
import Network.Socket (Socket)

-- | A control line. It drops and opens again while the environment stays
--   the same.
data AvrEnv = AvrEnv
  { line :: TVar (Maybe Socket)
  -- ^ The open socket; 'Nothing' while the line is down.
  , answers :: TChan (Maybe AvrResponse)
  -- ^ Every line the receiver sends; 'Nothing' when the line drops.
  , lock :: MVar ()
  -- ^ Held while a command waits for its answer: one at a time.
  , params :: AvrParams
  }

instance HasLogger AvrEnv where
  loggerOf env = loggerOf env.params

-- | An action on a control line.
type AvrM = App AvrEnv
