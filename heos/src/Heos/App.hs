-- |
-- Module      : Heos.App
-- Description : The monad every action of the library runs in
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- One monad for the whole library: 'IO' with a read-only environment.
-- Each layer names its own environment: a HEOS connection, the telnet
-- line, or the whole device.
module Heos.App (
  App,
  runApp,
  within,
) where

import Control.Monad.Reader (MonadIO, MonadReader, ReaderT (runReaderT), withReaderT)
import UnliftIO (MonadUnliftIO)

-- | An action that runs in 'IO' and can read an environment of type @env@.
newtype App env a = App {unApp :: ReaderT env IO a}
  deriving
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadUnliftIO
    , MonadReader env
    )

-- | Run an action with the given environment.
runApp :: env -> App env a -> IO a
runApp env m = runReaderT m.unApp env

-- | Run an action that needs only a part of the environment.
--
-- > within (.heos) :: App HeosEnv a -> App DeviceEnv a
within :: (outer -> inner) -> App inner a -> App outer a
within part m = App $ withReaderT part m.unApp
