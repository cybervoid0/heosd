module Heos.Device.Types (
  Catalogue (..),
  DeviceEnv (..),
  DeviceM,
  DeviceState (..),
  LiveState (..),
  onHeos,
  onAvr,
) where

import Control.Concurrent.STM (TVar)
import Control.Monad.Reader (asks)
import Data.Map.Strict (Map)
import Heos.App (App, runApp, within)
import Heos.Connection.Avr.Types (AvrConnection, AvrEnv)
import Heos.Connection.Heos.Types (HeosEnv)
import Heos.Logger (HasLogger (..))
import Heos.Types (Account, MusicSource, OnOff, PlayState, Player, SearchCriterion, SourceId, Track)
import UnliftIO (liftIO)

data DeviceState = DeviceState
  { catalogue :: Catalogue
  , live :: LiveState
  }

-- | What the device is: read at start-up, re-read on sources_changed and user_changed.
data Catalogue = Catalogue
  { player :: Player
  , players :: [Player]
  , sources :: [MusicSource]
  , criteria :: Map SourceId [SearchCriterion]
  , account :: Maybe Account
  }

-- | What the device is doing: read at start-up, updated from player events.
data LiveState = LiveState
  { nowPlaying :: Maybe Track
  , volume :: Int
  , muted :: OnOff -- separate from the volume: muted, the level is kept
  , playState :: PlayState
  }

data DeviceEnv = DeviceEnv
  { heos :: HeosEnv
  , avr :: Maybe AvrEnv
  , state :: TVar DeviceState
  }

instance HasLogger DeviceEnv where
  loggerOf env = loggerOf env.heos

type DeviceM = App DeviceEnv

onHeos :: App HeosEnv a -> App DeviceEnv a
onHeos = within (.heos)

onAvr :: AvrConnection a -> DeviceM (Maybe a)
onAvr act = asks (.avr) >>= traverse (\env -> liftIO (runApp env act))