module Heos.Connection.Types (
  HeosState (..),
  HeosSockets (..),
  EitherEnvelope,
  HeosConnection (..),
  HeosEnv (..),
  Waiting (..),
) where

import Control.Concurrent (MVar)
import Control.Concurrent.STM (TChan, TMVar, TVar)
import Control.Monad.Reader (MonadIO, MonadReader, ReaderT)
import Data.Map (Map)
import Data.Text (Text)
import Heos.Device.Parameters (HeosParams (..))
import Heos.Envelope.Heos (Envelope, HeosEvent)
import Heos.Error (ConnectionError)
import Heos.Logger (HasLogger (..))
import Heos.Types.Player (PlayerId)
import Network.Socket (HostAddress, Socket)
import UnliftIO (MonadUnliftIO)

type EitherEnvelope = Either ConnectionError Envelope

-- | The two TCP sockets to the device, as the vendor recommends: one
--   carries notifications, the other carries commands, so a burst of
--   events never delays a reply.
data HeosSockets = HeosSockets
  { address :: HostAddress
  , events :: Socket
  , commands :: Socket
  }

data Waiting = Waiting
  { path :: Text
  , box :: TMVar EitherEnvelope
  }

-- | Everything the two sockets share. The cells are created once per
--   connection in 'runConnection'; both readers and every sender use them.
data HeosState = HeosState
  { events :: TChan HeosEvent
  -- ^ broadcast: the reader writes, subscribers read their own copies via 'subscribe'
  , waiting :: TVar (Map Int Waiting)
  -- ^ commands in flight, by SEQUENCE: where the reader puts each reply
  , nextSeq :: TVar Int
  -- ^ the one SEQUENCE counter for this connection
  , sendLock :: MVar ()
  -- ^ one command in flight at a time, across both sockets; see 'sendOn'
  , pid :: MVar PlayerId
  }

-- | A live link to one HEOS device: the sockets and what they share.
--   Handed to the user's action; abstract outside this module.
data HeosEnv = HeosEnv
  { sockets :: HeosSockets
  , params :: HeosParams
  , state :: HeosState
  }

instance HasLogger HeosEnv where
  loggerOf env = loggerOf env.params

newtype HeosConnection a = HeosConnection {unHeosConnection :: ReaderT HeosEnv IO a}
  deriving (Functor, Applicative, Monad, MonadIO, MonadUnliftIO, MonadReader HeosEnv)
