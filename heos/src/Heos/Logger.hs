module Heos.Logger (
  HasLogger (..),
  Logger (..),
  Severity (..),
  capturing,
  loggedInfo,
  loggedDebug,
  logged,
  logMsg,
  newLogger,
  scoped,
  timed,
) where

import Control.Concurrent (newMVar, withMVar)
import Control.Monad (when)
import Control.Monad.Reader (MonadIO (liftIO), MonadReader, asks)
import Data.Aeson (FromJSON (..), withText)
import Data.Function ((&))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Data.Text.IO (hPutStrLn)
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import System.IO (Handle)
import GHC.Clock (getMonotonicTime)
import UnliftIO (MonadUnliftIO)
import UnliftIO.Exception (Exception (displayException), throwIO, tryAny)

data Severity = Debug | Info | Warn | Error deriving (Eq, Ord, Show)
instance FromJSON Severity where
  parseJSON = withText "LogLevel" $ \case
    "debug" -> pure Debug
    "info" -> pure Info
    "warn" -> pure Warn
    "error" -> pure Error
    other -> fail ("unknown log level: " <> show other <> ", expected debug, info, warn or error")

newtype Logger = Logger {logAt :: Severity -> String -> IO ()}
  deriving newtype (Semigroup, Monoid)

class HasLogger a where
  loggerOf :: a -> Logger

-- | Сам логгер тоже годится как окружение: так пишут в лог там, где
--   ни соединения, ни устройства ещё нет.
instance HasLogger Logger where
  loggerOf = id

newLogger :: Handle -> Severity -> IO Logger
newLogger h minSev = do
  lock <- newMVar ()
  pure . Logger $ \sev msg -> when (sev >= minSev) $ do
    -- Local time: the log is read next to a clock on the wall.
    now <- getZonedTime
    let stamp = now & formatTime defaultTimeLocale "%F %T" & T.pack
        severity = sev & show & T.pack & T.toUpper
        message = T.pack msg
        line = T.unwords [stamp, severity, message]
    withMVar lock $ \_ -> hPutStrLn h line

scoped :: String -> Logger -> Logger
scoped name inner = Logger $ \sev msg -> inner.logAt sev (name <> ": " <> msg)

-- | Measures the execution time of the function. Returns ms
timed :: (MonadIO m) => m a -> m (a, Int)
timed action = do
  -- Часы из GHC.Clock, в секундах. Одноимённая функция из unliftio на
  -- этой машине считает в наносекундах, и в лог уходило "54962875000 ms".
  t0 <- liftIO getMonotonicTime
  result <- action
  t1 <- liftIO getMonotonicTime
  let t = t1 - t0
  pure (result, round (t * 1000))

loggedInfo :: (MonadReader env m, HasLogger env, MonadUnliftIO m) => String -> m a -> m a
loggedInfo = logged Info

loggedDebug :: (MonadReader env m, HasLogger env, MonadUnliftIO m) => String -> m a -> m a
loggedDebug = logged Debug

-- | Пишет строку в лог того окружения, в котором вызвана.
--   Пример: logMsg Warn "link closed" внутри HeosConnection
--   напишет через логгер из HeosEnv.
logMsg :: (MonadReader env m, HasLogger env, MonadIO m) => Severity -> String -> m ()
logMsg sev msg = do
  logger <- asks loggerOf
  liftIO (logger.logAt sev msg)

-- | Выполняет действие, пишет в лог, сколько оно заняло, или с чем упало.
--   Пример: loggedM Info "player/get_volume" act пишет
--   "player/get_volume executed in 12 ms".
logged :: (MonadReader env m, HasLogger env, MonadUnliftIO m) => Severity -> String -> m a -> m a
logged severity msg act = do
  (reply, time) <- timed (tryAny act)
  case reply of
    Left e -> logMsg Warn $ msg <> " has failed with: " <> displayException e <> " in " <> show time <> " ms"
    Right _ -> logMsg severity $ msg <> " executed in " <> show time <> " ms"
  either throwIO pure reply

capturing :: IO (Logger, IO [(Severity, String)])
capturing = do
  ref <- newIORef []
  let write sev msg = atomicModifyIORef' ref (\seen -> ((sev, msg) : seen, ()))
  pure (Logger write, reverse <$> readIORef ref)
