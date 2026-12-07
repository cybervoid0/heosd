module Heos.Logger (
  HasLogger (..),
  Logger (..),
  Severity (..),
  capturing,
  loggedInfo,
  loggedDebug,
  logged,
  newLogger,
  scoped,
  timed,
) where

import Control.Concurrent (newMVar, withMVar)
import Control.Exception (Exception (displayException), SomeException, throwIO, try)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), withText)
import Data.Function ((&))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Data.Text.IO (hPutStrLn)
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import GHC.Clock (getMonotonicTime)
import System.IO (Handle)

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
timed :: IO a -> IO (a, Int)
timed action = do
  t0 <- getMonotonicTime -- GHC.Clock, seconds
  result <- action
  t1 <- getMonotonicTime
  let t = t1 - t0
  pure (result, round (t * 1000))

loggedInfo :: Logger -> String -> IO a -> IO a
loggedInfo = logged Info

loggedDebug :: Logger -> String -> IO a -> IO a
loggedDebug = logged Debug

logged :: Severity -> Logger -> String -> IO a -> IO a
logged severity logger msg act = do
  (reply, time) <- timed (try @SomeException act)
  case reply of
    Left e -> logAt logger Warn $ msg <> " has failed with: " <> displayException e <> " in " <> show time <> " ms"
    Right _ -> logAt logger severity $ msg <> " executed in " <> show time <> " ms"
  either throwIO pure reply

capturing :: IO (Logger, IO [(Severity, String)])
capturing = do
  ref <- newIORef []
  let write sev msg = atomicModifyIORef' ref (\seen -> ((sev, msg) : seen, ()))
  pure (Logger write, reverse <$> readIORef ref)
