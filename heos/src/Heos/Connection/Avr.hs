-- |
-- Module      : Heos.Connection.Avr
-- Description : The receiver's control line
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The connection to the receiver's own control port (telnet), used for
-- what HEOS cannot do: power.
module Heos.Connection.Avr (
  withAvr,
  sendAvrCommand,
  answerOf,
  parseAddress,
) where

import Control.Concurrent qualified as CC
import Control.Concurrent.Async qualified as A
import Control.Concurrent.STM qualified as STM
import Control.Exception qualified as Ex
import Control.Monad (unless, void)
import Control.Monad.Reader (ask, asks)
import Data.ByteString (ByteString)
import Data.IP (IPv4, toHostAddress)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void, absurd)
import Heos.App (runApp)
import Heos.Command.Avr (AvrCommand (..), renderAvrCommand)
import Heos.Connection.Avr.Types (AvrEnv (..), AvrM)
import Heos.Connection.Framing (readLines)
import Heos.Device.Parameters (AvrParams (..))
import Heos.Envelope.Avr (AvrResponse (..), decodeAvrLine)
import Heos.Error (AvrError (..), ConnectionError (ConnectionLost))
import Heos.Logger (Severity (..), logMsg, loggedDebug, timed)
import Heos.Time (toMicros)
import Network.Socket qualified as S
import Network.Socket.ByteString qualified as BS
import System.Timeout qualified as TO
import Text.Read (readMaybe)
import UnliftIO qualified as U
import UnliftIO.Concurrent qualified as CCU

-- What ends a line on the control line.
lineEnd :: ByteString
lineEnd = "\r"

-- | Keep the control line to this address open while the action runs, and
--   close it afterwards. The action gets 'Nothing' when no parameters are
--   given.
--
--   A line that does not open or drops later is no reason to stop: the
--   action goes on, commands throw 'AvrUnavailable', and the line is
--   opened again: at once when it had been working, otherwise every
--   'reopenDelay'. The action starts after the first attempt, so a line
--   that opens at all is open from the start.
withAvr :: Maybe AvrParams -> S.HostAddress -> (Maybe AvrEnv -> IO a) -> IO a
withAvr Nothing _ act = act Nothing
withAvr (Just params) hostAddr act = do
  line <- STM.newTVarIO Nothing
  answers <- STM.newBroadcastTChanIO
  lock <- CC.newMVar ()
  tried <- CC.newEmptyMVar
  let env = AvrEnv{line, answers, lock, params}
      firstTried = void (CC.tryPutMVar tried ())
  A.race (runApp env (keepOpen hostAddr firstTried)) (CC.takeMVar tried >> act (Just env)) >>= either absurd pure

-- Opens the line, reads it until it drops, and starts over. The callback
-- runs after every attempt to open it.
keepOpen :: S.HostAddress -> IO () -> AvrM Void
keepOpen hostAddr afterAttempt = asks (.params) >>= go Warn
 where
  -- An address without a control port refuses every time: that is worth a
  -- warning once, not every ten seconds.
  go severity params = do
    let sockAddr = S.SockAddrInet params.port hostAddr
        refused e = do
          logMsg severity $ "AVR: cannot connect to " <> show sockAddr <> ": " <> Ex.displayException e
          (Debug, False) <$ U.liftIO afterAttempt
        opened sock = do
          logMsg Info $ "AVR: connected to " <> show sockAddr
          (why, ms) <- timed $ readUntilDrop sock (U.liftIO afterAttempt)
          logMsg Warn $ "AVR: the line to " <> show sockAddr <> " dropped: " <> Ex.displayException why
          pure (Warn, ms * 1000 >= toMicros params.reopenDelay)
    (next, held) <- withAvrSocket params sockAddr (either refused opened)
    -- A line that held is opened again at once. One that drops as soon as
    -- it opens would be called without end: that one waits.
    unless held $ CCU.threadDelay (toMicros params.reopenDelay)
    go next params

-- A socket connected to the control port, closed when the action ends; or
-- why there is none: the port cannot be reached, or the program is out of
-- file descriptors.
withAvrSocket :: AvrParams -> S.SockAddr -> (Either Ex.IOException S.Socket -> AvrM a) -> AvrM a
withAvrSocket params sockAddr act =
  U.bracket (U.tryIO . U.liftIO $ S.socket S.AF_INET S.Stream S.defaultProtocol) (mapM_ (U.liftIO . S.close)) $ \case
    Left e -> act (Left e)
    Right sock -> do
      connected <- U.tryIO . U.liftIO $ TO.timeout (toMicros params.requestTimeout) (S.connect sock sockAddr)
      act $ case connected of
        Left e -> Left e
        Right Nothing -> Left (userError "no answer in time")
        Right (Just ()) -> Right sock

-- Marks the line open, runs the callback, and hands out every line that
-- comes until the line drops. Returns why it dropped.
readUntilDrop :: S.Socket -> AvrM () -> AvrM ConnectionError
readUntilDrop sock whenOpen = do
  AvrEnv{line, answers, params = AvrParams{chunkLength, maxLineLength}} <- ask
  let open = U.atomically $ STM.writeTVar line (Just sock)
      -- Whoever waits for an answer learns at once that none will come.
      dropped = U.atomically $ STM.writeTVar line Nothing >> STM.writeTChan answers Nothing
      reading = readLines lineEnd chunkLength maxLineLength sock $ U.atomically . STM.writeTChan answers . Just . decodeAvrLine
  U.bracket_ open dropped $
    whenOpen >> fmap absurd reading `U.catches` [U.Handler pure, U.Handler $ \(_ :: U.IOException) -> pure ConnectionLost]

-- | Send a command and wait for its answer. Throws 'AvrNoReply' when none
--   comes in time, 'AvrUnavailable' when the line is not open, and
--   'AvrLineDropped' when it drops before the answer.
sendAvrCommand :: AvrCommand a -> AvrM a
sendAvrCommand cmd = do
  AvrEnv{line, answers, lock, params} <- ask
  U.withMVar lock $ \_ -> do
    -- Both in one step: a drop after it is sure to reach the copy.
    (mbSock, incoming) <- U.atomically $ (,) <$> STM.readTVar line <*> STM.dupTChan answers
    sock <- maybe (U.throwIO AvrUnavailable) pure mbSock
    loggedDebug ("AVR " <> show cmd) $ do
      U.handleIO (const $ U.throwIO AvrLineDropped) . U.liftIO $ BS.sendAll sock (renderAvrCommand cmd)
      U.timeout (toMicros params.requestTimeout) (awaitAnswer incoming) >>= maybe (U.throwIO AvrNoReply) pure
 where
  awaitAnswer incoming =
    U.atomically (STM.readTChan incoming)
      >>= maybe (U.throwIO AvrLineDropped) (maybe (awaitAnswer incoming) pure . answerOf cmd)

-- | The answer to this command, if this line is one.
answerOf :: AvrCommand a -> AvrResponse -> Maybe a
answerOf GetPower (PowerStatus pw) = Just pw
answerOf (SetPower expected) (PowerStatus actual)
  | expected == actual = Just ()
answerOf _ _ = Nothing

-- | An address out of its text. @"192.168.1.20"@ gives the address a
--   socket can connect to; @"kitchen"@ and @"300.1.1.1"@ give 'Nothing'.
parseAddress :: Text -> Maybe S.HostAddress
parseAddress = fmap toHostAddress . readMaybe @IPv4 . T.unpack
