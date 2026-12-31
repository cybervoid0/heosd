-- |
-- Module      : Heos.Logger
-- Description : The log the library writes to
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- A logger is a function from a severity and a line of text. The
-- library writes through the one it is given in its parameters; use
-- 'newLogger' for a file or a terminal, 'mempty' for silence.
module Heos.Logger (
  -- * Logger
  Logger (..),
  Severity (..),
  newLogger,
  scoped,
  capturing,

  -- * Writing from an action
  HasLogger (..),
  logMsg,
  logged,
  loggedInfo,
  loggedDebug,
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
import GHC.Clock (getMonotonicTime)
import System.IO (Handle, hSetEncoding, utf8)
import UnliftIO (MonadUnliftIO)
import UnliftIO.Exception (Exception (displayException), handleIO, throwIO, tryAny)

-- | How important a line is, from the least to the most.
data Severity = Debug | Info | Warn | Error deriving (Eq, Ord, Show)

-- | Read from @"debug"@, @"info"@, @"warn"@ or @"error"@.
instance FromJSON Severity where
  parseJSON = withText "LogLevel" $ \case
    "debug" -> pure Debug
    "info" -> pure Info
    "warn" -> pure Warn
    "error" -> pure Error
    other -> fail ("unknown log level: " <> show other <> ", expected debug, info, warn or error")

-- | Where log lines go. '<>' writes to both loggers, 'mempty' writes
--   nowhere.
newtype Logger = Logger
  { logAt :: Severity -> String -> IO ()
  -- ^ Write one line at the given severity.
  }
  deriving newtype (Semigroup, Monoid)

-- | Environments that carry a logger.
class HasLogger a where
  -- | The logger of this environment.
  loggerOf :: a -> Logger

-- | A logger is its own environment.
instance HasLogger Logger where
  loggerOf = id

-- | A logger that writes to a handle, one line per message, with the
--   local time and the severity in front. Lines below the given
--   severity are dropped. Safe to use from several threads.
--
--   Switches the handle to UTF-8, so that a player named @Кухня@ can be
--   written on a system without a locale. A line that cannot be written,
--   because the disk is full or the terminal is gone, is lost: a log is
--   no reason to stop the music.
--
-- > 2026-12-21 18:04:11 INFO Connected to 192.168.1.20:1255
newLogger :: Handle -> Severity -> IO Logger
newLogger h minSev = do
  hSetEncoding h utf8
  lock <- newMVar ()
  pure . Logger $ \sev msg -> when (sev >= minSev) $ do
    now <- getZonedTime
    let stamp = now & formatTime defaultTimeLocale "%F %T" & T.pack
        severity = sev & show & T.pack & T.toUpper
        message = T.pack msg
        line = T.unwords [stamp, severity, message]
    handleIO (const (pure ())) . withMVar lock $ \_ -> hPutStrLn h line

-- | The same logger with a name in front of every line.
--
-- > scoped "AVR" logger  -- writes "AVR: <message>"
scoped :: String -> Logger -> Logger
scoped name inner = Logger $ \sev msg -> inner.logAt sev (name <> ": " <> msg)

-- | Run an action and return its result with the time it took, in
--   milliseconds.
timed :: (MonadIO m) => m a -> m (a, Int)
timed action = do
  t0 <- liftIO getMonotonicTime
  result <- action
  t1 <- liftIO getMonotonicTime
  let t = t1 - t0
  pure (result, round (t * 1000))

-- | 'logged' at 'Info'.
loggedInfo :: (MonadReader env m, HasLogger env, MonadUnliftIO m) => String -> m a -> m a
loggedInfo = logged Info

-- | 'logged' at 'Debug'.
loggedDebug :: (MonadReader env m, HasLogger env, MonadUnliftIO m) => String -> m a -> m a
loggedDebug = logged Debug

-- | Write a line to the logger of the current environment.
logMsg :: (MonadReader env m, HasLogger env, MonadIO m) => Severity -> String -> m ()
logMsg sev msg = do
  logger <- asks loggerOf
  liftIO (logger.logAt sev msg)

-- | Run an action and log how long it took. A failure is logged at
--   'Warn' and rethrown.
--
-- > logged Info "player/get_volume" act
-- > -- writes "player/get_volume executed in 12 ms"
logged :: (MonadReader env m, HasLogger env, MonadUnliftIO m) => Severity -> String -> m a -> m a
logged severity msg act = do
  (reply, time) <- timed (tryAny act)
  case reply of
    Left e -> logMsg Warn $ msg <> " has failed with: " <> displayException e <> " in " <> show time <> " ms"
    Right _ -> logMsg severity $ msg <> " executed in " <> show time <> " ms"
  either throwIO pure reply

-- | A logger that keeps its lines in memory, and an action that returns
--   them in the order written. Meant for tests.
capturing :: IO (Logger, IO [(Severity, String)])
capturing = do
  ref <- newIORef []
  let write sev msg = atomicModifyIORef' ref (\seen -> ((sev, msg) : seen, ()))
  pure (Logger write, reverse <$> readIORef ref)
