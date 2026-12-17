module Heos.Connection.Heos (
  -- запуск
  withConnection,
  runHeos,
  -- команды и события
  sendCommand,
  sendEventCommand,
  subscribe,
  getPlayerId,
  -- для тестов: соединение поверх готовых сокетов
  newEnv,
  serving,
  readPid,
  findBox,
) where

import Control.Concurrent (newEmptyMVar, newMVar)
import Control.Concurrent.STM (newBroadcastTChanIO, newTVarIO)
import Control.Monad (forM_, forever, unless)
import Control.Monad.Reader (MonadIO (liftIO), MonadReader (ask), ReaderT (runReaderT), asks)
import Data.Aeson (eitherDecodeStrict)
import Data.ByteString qualified as BS
import Data.Foldable (asum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void, absurd)
import Heos.Command.Heos (Command (..), commandParts, decodeReply, renderCommand)
import Heos.Connection.Framing (readLines)
import Heos.Connection.Types (
  EitherEnvelope,
  HeosConnection (..),
  HeosEnv (..),
  HeosSockets (..),
  HeosState (..),
  Waiting (..),
 )
import Heos.Device.Parameters (HeosParams (..))
import Heos.Envelope.Heos (
  Envelope (..),
  HeosEvent (..),
  HeosHeader (..),
  HeosResult (..),
  IncomingEnvelope (..),
  classifyEnvelope,
  findError,
 )
import Heos.Error (CommandError (..), ConnectionError (..))
import Heos.Logger (Severity (..), logMsg, loggedDebug, loggedInfo)
import Heos.Time (toMicros)
import Heos.Types (Player (pid), PlayerId)
import Heos.Url (decodeQuery, lookupParam)
import Network.Socket (Family (..), HostAddress, SockAddr (..), Socket, SocketType (..), close, connect, defaultProtocol, socket)
import Network.Socket.ByteString (sendAll)
import Text.Read (readMaybe)
import UnliftIO qualified as U
import UnliftIO.Concurrent (threadDelay)

lineEnd :: BS.ByteString
lineEnd = "\r\n"

-- | Returns currently connected player's ID
getPlayerId :: HeosConnection PlayerId
getPlayerId = asks (.state.pid) >>= U.readMVar

-- | Спрашивает у устройства список плееров и кладёт pid первого в окружение.
readPid :: HeosConnection ()
readPid = do
  cSock <- asks (.sockets.commands)
  players <- sendOn cSock GetPlayers
  player <- maybe (U.throwIO NoPlayers) pure (listToMaybe players)
  asks (.state.pid) >>= \cell -> U.putMVar cell player.pid

-- | One TCP socket connected to the address, closed when the action is
--   done, however it ends.
withSocket :: SockAddr -> (Socket -> IO a) -> IO a
withSocket addr act = U.bracket open close $ \s -> connectOrLost s >> act s
 where
  open = socket AF_INET Stream defaultProtocol
  connectOrLost s = connect s addr `U.catch` \(_ :: U.IOException) -> U.throwIO ConnectionLost

-- | Open both sockets to the device, run the start-up sequence, then the
--   action.
withConnection :: HeosParams -> HeosConnection a -> HostAddress -> IO a
withConnection params act hostAddr =
  withSocket sockAddr $ \eSock ->
    withSocket sockAddr $ \cSock -> do
      let sockets = HeosSockets hostAddr eSock cSock
      env <- newEnv params sockets
      runHeos env $ serving (readPid >> act)
 where
  sockAddr = SockAddrInet params.port hostAddr

runHeos :: HeosEnv -> HeosConnection a -> IO a
runHeos env conn = runReaderT (unHeosConnection conn) env

-- | Run them all; the first to end, or to fail, takes the rest down with it.
together :: [HeosConnection Void] -> HeosConnection Void
together = U.runConcurrently . asum . map U.Concurrently

-- | Создаёт ячейки соединения. pid пуст, пока его не заполнит 'readPid'.
newEnv :: HeosParams -> HeosSockets -> IO HeosEnv
newEnv params sockets = do
  events <- newBroadcastTChanIO
  waiting <- newTVarIO Map.empty
  nextSeq <- newTVarIO 0
  sendLock <- newMVar ()
  pid <- newEmptyMVar
  let state = HeosState{events, waiting, nextSeq, sendLock, pid}
  pure HeosEnv{sockets, params, state}

-- | Выполняет действие, пока рядом работают reader и heartbeat обоих сокетов.
--   Кто закончился первым, тот гасит остальных.
serving :: HeosConnection a -> HeosConnection a
serving act = do
  sockets <- asks (.sockets)
  let dead e
        | Just (U.SomeAsyncException inner) <- U.fromException e = U.throwIO inner
        | Just (ce :: ConnectionError) <- U.fromException e = U.throwIO ce
        | otherwise = U.throwIO (BackgroundFailure e)
      bg =
        U.handle dead . together $
          [ heartBeat sockets.events
          , heartBeat sockets.commands
          , reader sockets.events
          , reader sockets.commands
          ]
  U.race bg act >>= either absurd pure

-- | The only thread that reads this socket. Cuts the stream into lines
--   and routes each: events to subscribers, replies to the box 'findBox'
--   picks, strays and "command under process" dropped. An empty recv is
--   the device hanging up: 'ConnectionLost', and every waiting box gets
--   it too. A line longer than 'maxLineLength' is 'LineTooLong', so the
--   buffer stays bounded.
reader :: Socket -> HeosConnection Void
reader sock = do
  maxLen <- asks (.params.maxLineLength)
  readLines lineEnd chunkLen maxLen sock route `U.finally` failAll
 where
  chunkLen = 4096
  -- одна полная строка: разобрать и доставить по назначению
  route bs = do
    HeosState{events, waiting} <- asks (.state)
    let eitherIncEnv = classifyEnvelope <$> eitherDecodeStrict bs
    case eitherIncEnv of
      Right (IncomingEvent event _) -> U.atomically . U.writeTChan events $ event
      Right (IncomingPending _) -> pure ()
      Right (IncomingResponse env) -> do
        delivered <- U.atomically $ do
          waitMap <- U.readTVar waiting
          let HeosHeader{command, message} = env.heos
              mbBox = findBox command message waitMap
          maybe (pure False) (\box -> U.tryPutTMVar box (Right env)) mbBox
        unless delivered $ logMsg Warn ("Stray reply: " <> show env)
      Left err -> logMsg Warn $ "Unreadable line: " <> show bs <> ": " <> err
  -- при любом завершении (`finally`): пройти по всей карте, положить в каждую коробочку `Left ConnectionLost`, карту очистить.
  failAll = do
    waiting <- asks (.state.waiting)
    U.atomically $ do
      mapping <- U.readTVar waiting
      forM_ mapping $ \w -> U.tryPutTMVar w.box (Left ConnectionLost)
      U.writeTVar waiting Map.empty

-- | Which waiting box a reply belongs to. SEQUENCE is echoed only when
--   the command had arguments; without it, the single box in flight is
--   the candidate ('sendLock' allows one). Either way the box must wait
--   for the same command path: a late reply to an abandoned command
--   never stands in for the next one. Nothing means nobody is waiting.
findBox :: Text -> Maybe Text -> Map Int Waiting -> Maybe (U.TMVar EitherEnvelope)
findBox cmdPath mbMsg boxes = (.box) <$> (candidate >>= same)
 where
  candidate = case seqNo of
    Just sn -> Map.lookup sn boxes
    Nothing -> case Map.elems boxes of [w] -> Just w; _ -> Nothing
  same w = if w.path == cmdPath then Just w else Nothing
  seqNo = mbMsg >>= lookupParam "SEQUENCE" . decodeQuery >>= readMaybe . T.unpack

-- | A private copy of the event stream, seeing only events from now on.
--   The copy is unbounded: subscribe from a thread that keeps reading
--   as long as it holds the channel, or the copy grows with every event.
subscribe :: HeosConnection (U.TChan HeosEvent)
subscribe = asks (.state.events) >>= liftIO . U.atomically . U.dupTChan

-- | Send a command and wait for its reply. Holds 'sendLock' for the whole
--   exchange, so commands go one at a time. The box is registered before
--   the bytes go out, or a fast reply could arrive before anyone waits
--   for it, and removed however the wait ends: reply, timeout, cancel.
--   No reply in time is 'NoReply', a fail reply is 'Refused'.
sendOn :: Socket -> Command a -> HeosConnection a
sendOn sock cmd = do
  HeosEnv{state, params} <- ask
  U.withMVar state.sendLock $ \_ -> do
    seqNo <- U.atomically $ U.readTVar state.nextSeq <* U.modifyTVar' state.nextSeq (+ 1)
    box <- U.newEmptyTMVarIO
    let waiting = Waiting{box, path = fst . commandParts $ cmd}
        register = U.atomically $ U.modifyTVar' state.waiting (Map.insert seqNo waiting)
        forget = U.atomically $ U.modifyTVar' state.waiting (Map.delete seqNo)
    U.bracket_ register forget $ do
      -- заменить IOException на ConnectionLost при отправке байтов в сокет
      U.handle (\(_ :: U.IOException) -> U.throwIO ConnectionLost) $ liftIO (sendAll sock (renderCommand seqNo cmd))
      -- `reader` уже получил ответ на эту команду и положил в ячейку, нужно её достать и вернуть, а в случае если не уложились в таймаут - бросить исключение
      env <- U.timeout (toMicros params.commandTimeout) (U.atomically $ U.takeTMVar box) >>= maybe (U.throwIO NoReply) (either U.throwIO pure)
      case (env.heos.result, env.heos.message) of
        (Just Fail, mbMsg) -> U.throwIO (findError (fromMaybe "" mbMsg))
        _ -> either U.throwIO pure $ decodeReply env cmd

sendEventCommand :: Command a -> HeosConnection a
sendEventCommand cmd = loggedInfo (show cmd) $ asks (.sockets.events) >>= (`sendOn` cmd)

-- | Send a command via established HEOS connection
sendCommand :: Command a -> HeosConnection a
sendCommand cmd = loggedInfo (show cmd) $ asks (.sockets.commands) >>= (`sendOn` cmd)

-- | Keep one socket alive: a heart_beat every 'heartbeatDelay'. The device
--   drops a socket that stays silent, so each socket gets its own. A beat
--   without a reply throws, which is how a dead link is noticed.
heartBeat :: Socket -> HeosConnection Void
heartBeat sock = do
  delay <- asks (.params.heartbeatDelay)
  forever $ threadDelay (toMicros delay) >> loggedDebug (show HeartBeat) (sendOn sock HeartBeat)
