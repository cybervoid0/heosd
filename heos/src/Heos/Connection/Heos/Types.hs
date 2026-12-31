-- |
-- Module      : Heos.Connection.Heos.Types
-- Description : The environment of a HEOS connection
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- What an open HEOS connection consists of.
module Heos.Connection.Heos.Types (
  HeosEnv (..),
  HeosM,
  HeosSockets (..),
  HeosState (..),
  Waiting (..),
  EitherEnvelope,
) where

import Control.Concurrent (MVar)
import Control.Concurrent.STM (TChan, TMVar, TVar)
import Data.Map (Map)
import Data.Text (Text)
import Heos.App (App)
import Heos.Device.Parameters (HeosParams (..))
import Heos.Envelope.Heos (Envelope, HeosEvent)
import Heos.Error (ConnectionError)
import Heos.Logger (HasLogger (..))
import Heos.Types.Player (Player)
import Network.Socket (HostAddress, Socket)

-- | What a waiting command receives: its reply, or the news that the
--   connection is gone.
type EitherEnvelope = Either ConnectionError Envelope

-- | The two TCP sockets to the device, as the vendor recommends: one
--   for events, one for commands, so a burst of events never delays a
--   reply.
data HeosSockets = HeosSockets
  { address :: HostAddress
  , events :: Socket
  , commands :: Socket
  }

-- | A command that was sent and not answered yet.
data Waiting = Waiting
  { path :: Text
  -- ^ The command, such as @player\/get_volume@.
  , box :: Maybe (TMVar EitherEnvelope)
  -- ^ Where the reply is put. 'Nothing' when nobody waits any longer: the
  --   time was up, but the reply may still come.
  }

-- | What the two sockets share, created once per connection.
data HeosState = HeosState
  { events :: TChan HeosEvent
  -- ^ Every event the device sends; read a copy of it with
  --   'Heos.Connection.Heos.subscribe'.
  , waiting :: TVar (Map Int Waiting)
  -- ^ The commands not answered yet, by sequence number.
  , nextSeq :: TVar Int
  -- ^ The sequence number of the next command.
  , sendLock :: MVar ()
  -- ^ Held until a command is answered or its time is up: one at a time.
  , player :: MVar Player
  -- ^ The player the commands go to.
  }

-- | An open connection to one HEOS device.
data HeosEnv = HeosEnv
  { sockets :: HeosSockets
  , params :: HeosParams
  , state :: HeosState
  }

instance HasLogger HeosEnv where
  loggerOf env = loggerOf env.params

-- | An action on an open HEOS connection.
type HeosM = App HeosEnv
