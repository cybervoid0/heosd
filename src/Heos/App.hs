module Heos.App (
  App,
  runApp,
  within,
) where

import Control.Monad.Reader (MonadIO, MonadReader, ReaderT (runReaderT), withReaderT)
import UnliftIO (MonadUnliftIO)

newtype App env a = App {unApp :: ReaderT env IO a}
  deriving
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadUnliftIO
    , MonadReader env
    )

runApp :: env -> App env a -> IO a
runApp env m = runReaderT m.unApp env

within :: (outer -> inner) -> App inner a -> App outer a
within part m = App $ withReaderT part m.unApp
