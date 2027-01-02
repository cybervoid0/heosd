-- |
-- Module      : Heos.Device.Types
-- Description : A connected device and what is known about it
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The environment of a connected device, and the state the library
-- keeps about it.
module Heos.Device.Types (
  -- * The device
  DeviceEnv (..),
  DeviceM,
  onHeos,
  onAvr,

  -- * Its state
  DeviceState (..),
  Catalogue (..),
  LiveState (..),
) where

import Control.Concurrent.STM (TVar)
import Control.Monad.Reader (asks)
import Data.Map.Strict (Map)
import Heos.App (App, runApp, within)
import Heos.Connection.Avr.Types (AvrEnv, AvrM)
import Heos.Connection.Heos.Types (HeosEnv)
import Heos.Logger (HasLogger (..))
import Heos.Types (Account, MusicSource, OnOff, PlayState, Player, RepeatMode, SearchCriterion, SourceId, Track)
import UnliftIO (MVar, liftIO)

-- | Everything known about the device.
data DeviceState = DeviceState
  { catalogue :: Catalogue
  , live :: LiveState
  }

-- | What the device is: read when the connection opens, and read again
--   when the device reports that its sources or its user changed, or when
--   there is nowhere to search.
data Catalogue = Catalogue
  { player :: Player
  -- ^ The player the commands go to.
  , players :: [Player]
  -- ^ Every player the device knows of.
  , sources :: [MusicSource]
  , criteria :: Map SourceId [SearchCriterion]
  -- ^ How each source can be searched: an empty list when it cannot be. A
  --   source that has not told is not here.
  -- ^ How each source can be searched.
  , account :: Maybe Account
  -- ^ The HEOS account, when signed in.
  }

-- | What the device is doing: read when the connection opens, and kept
--   current from the device's events.
data LiveState = LiveState
  { nowPlaying :: Maybe Track
  -- ^ 'Nothing' when the player is idle.
  , volume :: Int
  -- ^ From 0 to 100.
  , muted :: OnOff
  -- ^ Muting keeps the volume level.
  , playState :: PlayState
  , repeatMode :: RepeatMode
  , shuffle :: OnOff
  }

-- | A connected device: the HEOS connection, the control line unless it is
--   switched off, and the state.
data DeviceEnv = DeviceEnv
  { heos :: HeosEnv
  , avr :: Maybe AvrEnv
  , state :: TVar DeviceState
  , queueLock :: MVar ()
  -- ^ Held while one addition to the queue waits for the device to confirm it.
  }

instance HasLogger DeviceEnv where
  loggerOf env = loggerOf env.heos

-- | An action on a connected device. Run it with 'runApp'.
type DeviceM = App DeviceEnv

-- | Run an action of the HEOS connection on the device.
onHeos :: App HeosEnv a -> App DeviceEnv a
onHeos = within (.heos)

-- | Run an action of the control line on the device; 'Nothing' when
--   the line is switched off in the parameters.
onAvr :: AvrM a -> DeviceM (Maybe a)
onAvr act = asks (.avr) >>= traverse (\env -> liftIO (runApp env act))
