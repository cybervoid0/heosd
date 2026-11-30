module App where

import Control.Monad.Trans.Reader (ReaderT)
import Heos (Device, Logger)

data Env = Env
  { getDevice :: IO Device
  , logger :: Logger
  }

type App = ReaderT Env IO