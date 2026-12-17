module Heos.Device.Types (
  Catalogue (..),
  DeviceM (..),
  DeviceEnv (..),
  DeviceState (..),
  LiveState (..),
  runDevice,
  onHeos,
  onAvr,
) where

import Control.Monad.Reader (MonadIO (liftIO), MonadReader, ReaderT (runReaderT), asks)
import Data.Map.Strict (Map)
import Heos.Connection.Avr (AvrConnection, AvrEnv, runAvr)
import Heos.Connection.Heos (runHeos)
import Heos.Connection.Types (HeosConnection, HeosEnv)
import Heos.Logger (HasLogger (..))
import Heos.Types (Account, MusicSource, OnOff, PlayState, Player, SearchCriterion, SourceId, Track)
import UnliftIO qualified as U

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
  , state :: U.TVar DeviceState
  }

instance HasLogger DeviceEnv where
  loggerOf env = loggerOf env.heos

newtype DeviceM a = Device {unDevice :: ReaderT DeviceEnv IO a} deriving (Functor, Applicative, Monad, MonadIO, U.MonadUnliftIO, MonadReader DeviceEnv)

-- | Выполняет действие устройства на этом окружении. Единственный вход в
--   'DeviceM' из IO.
runDevice :: DeviceEnv -> DeviceM a -> IO a
runDevice env m = runReaderT (unDevice m) env

-- | Выполняет действие HEOS-соединения на соединении этого устройства.
--   Пример: onHeos (sendCommand GetPlayers)
onHeos :: HeosConnection a -> DeviceM a
onHeos act = asks (.heos) >>= \env -> liftIO (runHeos env act)

-- | Выполняет телнет-действие, если линия есть. Нет линии: Nothing.
--   Пример: onAvr (sendAvrCommand GetPower) даёт Just On или Nothing.
onAvr :: AvrConnection a -> DeviceM (Maybe a)
onAvr act = asks (.avr) >>= traverse (\env -> liftIO (runAvr env act))
