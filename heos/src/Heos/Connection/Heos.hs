-- |
-- Module      : Heos.Connection.Heos
-- Description : The connection to a HEOS device
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- Opens the connection, sends commands and waits for their replies, and
-- hands out the events the device sends.
module Heos.Connection.Heos (
  -- * Connecting
  withConnection,

  -- * Commands and events
  sendCommand,
  sendEventCommand,
  subscribe,
  getPlayer,
  getPlayerId,

  -- * A connection over sockets that are already open
  newEnv,
  serving,
  savePlayer,
  Owner (..),
  ownerOf,
) where

import Control.Concurrent (newEmptyMVar, newMVar)
import Control.Concurrent.STM (newBroadcastTChanIO, newTVarIO)
import Control.Monad (forM_, forever, void, when)
import Control.Monad.Reader (MonadIO (liftIO), MonadReader (ask), asks)
import Data.Aeson (eitherDecodeStrict)
import Data.ByteString qualified as BS
import Data.Foldable (asum)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime)
import Data.Void (Void, absurd)
import Heos.App (runApp)
import Heos.Command.Heos (Command (..), commandParts, decodeReply, renderCommand)
import Heos.Connection.Framing (readLines)
import Heos.Connection.Heos.Types (
  EitherEnvelope,
  HeosEnv (..),
  HeosM,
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
import Heos.Types (Player (..), PlayerId)
import Heos.Url (decodeQuery, lookupParam)
import Network.Socket (Family (..), HostAddress, SockAddr (..), Socket, ShutdownCmd (..), SocketType (..), close, connect, defaultProtocol, shutdown, socket)
import Network.Socket.ByteString (sendAll)
import Text.Read (readMaybe)
import UnliftIO qualified as U
import UnliftIO.Concurrent (threadDelay)

-- What ends a line of the protocol.
lineEnd :: BS.ByteString
lineEnd = "\r\n"

-- | Connect to the device at this address, run the action, and close
--   the connection afterwards. Throws 'ConnectionError' when the device
--   cannot be reached or the connection drops while the action runs.
withConnection :: HeosParams -> HeosM a -> HostAddress -> IO a
withConnection params act hostAddr =
  withSocket limit sockAddr $ \eSock ->
    withSocket limit sockAddr $ \cSock -> do
      let sockets = HeosSockets hostAddr eSock cSock
      env <- newEnv params sockets
      runApp env $ serving (savePlayer >> act)
 where
  sockAddr = SockAddrInet params.port hostAddr
  limit = params.commandTimeout

-- A socket connected to the address, closed when the action ends. Throws
-- ConnectionLost when the address does not answer in this time: left to
-- the system, a device that is switched off would take over a minute.
withSocket :: NominalDiffTime -> SockAddr -> (Socket -> IO a) -> IO a
withSocket limit addr act = U.bracket open close $ \s -> connectOrLost s >> act s
 where
  open = socket AF_INET Stream defaultProtocol
  connectOrLost s =
    (U.timeout (toMicros limit) (connect s addr) `U.catch` \(_ :: U.IOException) -> pure Nothing)
      >>= maybe (U.throwIO ConnectionLost) pure

-- | Send a command and wait for its reply. Commands go one at a time.
--
--   Throws 'Refused' when the device refuses the command, 'NoReply'
--   when no reply comes in time, 'Unreadable' when the reply cannot be
--   understood, and 'ConnectionLost' when the connection drops.
--
-- > volume <- sendCommand (GetVolume pid)
sendCommand :: Command a -> HeosM a
sendCommand cmd = loggedInfo (show cmd) $ asks (.sockets.commands) >>= (`sendOn` cmd)

-- | Like 'sendCommand', on the socket that carries events. For the
--   commands that concern that socket, such as
--   'RegisterForChangeEvents'.
sendEventCommand :: Command a -> HeosM a
sendEventCommand cmd = loggedInfo (show cmd) $ asks (.sockets.events) >>= (`sendOn` cmd)

-- Sends a command on the given socket and waits for its reply.
--
-- The exchange runs in a thread of its own. A caller that is cancelled goes
-- away at once, but the command stays on the wire until it is answered or
-- its time is up, and the next one waits for that. Otherwise the next one
-- could land in the middle of a half sent line, or get this one's reply.
sendOn :: Socket -> Command a -> HeosM a
sendOn sock cmd = do
  HeosEnv{state} <- ask
  U.mask_ $ do
    U.takeMVar state.sendLock
    let release = U.putMVar state.sendLock ()
    running <- U.asyncWithUnmask (\unmask -> unmask (exchange state) `U.finally` release) `U.onException` release
    U.wait running
 where
  exchange state = do
    seqNo <- U.atomically $ U.readTVar state.nextSeq <* U.modifyTVar' state.nextSeq (+ 1)
    box <- U.newEmptyTMVarIO
    let remember = U.modifyTVar' state.waiting . Map.insert seqNo . Waiting (fst (commandParts cmd))
        forget = U.modifyTVar' state.waiting (Map.delete seqNo)
        -- The reply may still come, and must not pass for that of a later
        -- command.
        giveUp = U.tryTakeTMVar box >>= \late -> late <$ when (isNothing late) (remember Nothing)
    U.atomically $ remember (Just box)
    sending (renderCommand seqNo cmd) `U.onException` U.atomically forget
    inTime (U.atomically $ U.takeTMVar box) >>= maybe (U.atomically giveUp) (pure . Just) >>= \case
      Nothing -> U.throwIO NoReply
      Just reply -> do
        U.atomically forget
        env <- either U.throwIO pure reply
        -- A reply that names an error is one, even without a result.
        let message = fromMaybe "" env.heos.message
            failed = env.heos.result == Just Fail || isNothing env.heos.result && isJust (lookupParam "eid" (decodeQuery message))
        if failed then U.throwIO (findError message) else either U.throwIO pure $ decodeReply env cmd
  inTime act = asks (.params.commandTimeout) >>= \limit -> U.timeout (toMicros limit) act
  -- A device that has stopped reading leaves a command half sent. Nothing
  -- can follow it on this socket, so the socket is closed: the reader sees
  -- that, and the connection is made anew.
  sending bytes =
    U.handle (\(_ :: U.IOException) -> U.throwIO ConnectionLost) $
      inTime (liftIO (sendAll sock bytes)) >>= \case
        Just () -> pure ()
        Nothing -> liftIO (shutdown sock ShutdownBoth) >> U.throwIO ConnectionLost

-- | A channel with every event the device sends from now on. Keep
--   reading it for as long as you hold it: unread events pile up in
--   memory.
subscribe :: HeosM (U.TChan HeosEvent)
subscribe = asks (.state.events) >>= liftIO . U.atomically . U.dupTChan

-- | The player the commands go to, as the device described it when the
--   connection opened: its name, id and address.
getPlayer :: HeosM Player
getPlayer = asks (.state.player) >>= U.readMVar

-- | The id of the player the commands go to.
getPlayerId :: HeosM PlayerId
getPlayerId = (.pid) <$> getPlayer

-- | An environment over two sockets that are already connected. The
--   player is not known until 'savePlayer' has run.
newEnv :: HeosParams -> HeosSockets -> IO HeosEnv
newEnv params sockets = do
  events <- newBroadcastTChanIO
  waiting <- newTVarIO Map.empty
  nextSeq <- newTVarIO 0
  sendLock <- newMVar ()
  player <- newEmptyMVar
  let state = HeosState{events, waiting, nextSeq, sendLock, player}
  pure HeosEnv{sockets, params, state}

-- | Run an action while the connection is being read and kept alive.
--   Without it no reply arrives. Throws 'ConnectionError' when the
--   connection drops.
serving :: HeosM a -> HeosM a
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

-- | The player with this name, in any letter case; without a name, the
--   first one. "kitchen" finds "Kitchen".
choosePlayer :: Maybe Text -> [Player] -> Either ConnectionError Player
choosePlayer _ [] = Left NoPlayers
choosePlayer Nothing (p : _) = Right p
choosePlayer (Just name) players =
  maybe (Left notFound) Right $ find (sameName . (.name)) players
 where
  sameName other = T.toCaseFold other == T.toCaseFold name
  notFound = PlayerNotFound name (map (.name) players)

-- | Ask the device for its players and remember the one the commands go
--   to: see 'choosePlayer'. Throws 'NoPlayers' when there are none, and
--   'PlayerNotFound' when none has the name asked for.
savePlayer :: HeosM ()
savePlayer = do
  cSock <- asks (.sockets.commands)
  playerName <- asks (.params.playerName)
  players <- sendOn cSock GetPlayers
  player <- either U.throwIO pure (choosePlayer playerName players)
  when (isNothing playerName && length players > 1) . logMsg Warn $
    let names = T.unpack . T.intercalate ", " . map (.name) $ players
     in "Several players, taking " <> T.unpack player.name <> ". To choose another, set playerName. Players here: " <> names
  asks (.state.player) >>= \cell -> U.putMVar cell player

-- Runs them all; the first to end or fail stops the rest.
together :: [HeosM Void] -> HeosM Void
together = U.runConcurrently . asum . map U.Concurrently

-- Reads one socket: events go to the subscribers, replies to the
-- commands that wait for them. When the socket closes, every waiting
-- command gets ConnectionLost.
reader :: Socket -> HeosM Void
reader sock = do
  maxLen <- asks (.params.maxLineLength)
  readLines lineEnd chunkLen maxLen sock route `U.finally` failAll
 where
  chunkLen = 4096
  route bs = do
    HeosState{events, waiting} <- asks (.state)
    let eitherIncEnv = classifyEnvelope <$> eitherDecodeStrict bs
    case eitherIncEnv of
      Right (IncomingEvent event _) -> U.atomically . U.writeTChan events $ event
      Right (IncomingPending _) -> pure ()
      Right (IncomingResponse env) -> do
        let HeosHeader{command, message} = env.heos
        verdict <- U.atomically $ do
          owner <- ownerOf command message <$> U.readTVar waiting
          case owner of
            Owner box -> void (U.tryPutTMVar box (Right env))
            Late seqNo -> U.modifyTVar' waiting (Map.delete seqNo)
            _ -> pure ()
          pure owner
        case verdict of
          Owner _ -> pure ()
          Unclear -> do
            logMsg Warn ("Cannot tell which " <> T.unpack command <> " this reply is to, connecting anew")
            U.throwIO ConnectionLost
          -- The whole line only at Debug: it may hold the account's email.
          _ -> do
            logMsg Warn ("Stray reply: " <> T.unpack command <> maybe "" ((", " <>) . show) env.heos.result)
            logMsg Debug ("Stray reply in full: " <> show env)
      Left err -> do
        logMsg Warn ("Unreadable line: " <> err)
        logMsg Debug ("Unreadable line in full: " <> show bs)
  failAll = do
    waiting <- asks (.state.waiting)
    U.atomically $ do
      mapping <- U.readTVar waiting
      forM_ (mapMaybe (.box) (Map.elems mapping)) $ \box -> U.tryPutTMVar box (Left ConnectionLost)
      U.writeTVar waiting Map.empty

-- Keeps one socket alive with a heartbeat every heartbeatDelay; a
-- heartbeat without a reply ends the connection.
heartBeat :: Socket -> HeosM Void
heartBeat sock = do
  delay <- asks (.params.heartbeatDelay)
  forever $ threadDelay (toMicros delay) >> loggedDebug (show HeartBeat) (sendOn sock HeartBeat)

-- | Whose reply has come.
data Owner
  = -- | Of the command that waits for it here.
    Owner (U.TMVar EitherEnvelope)
  | -- | Of the command with this number, which was given up on.
    Late Int
  | -- | Of nobody.
    Stranger
  | -- | Of one of several, and nothing tells which.
    Unclear
  deriving (Eq)

-- | Find out whose reply it is. Takes the command of the reply, its
--   message, and the commands that were sent and not answered yet.
--
--   A reply with a SEQUENCE belongs to the command with that number. The
--   device leaves it out of the replies it words itself, such as that to
--   @player\/get_volume@: those belong to the only command of that name.
--   When an earlier one of the same name was given up on, the reply may be
--   to either of them: the volume of a minute ago must not pass for that of
--   now.
ownerOf :: Text -> Maybe Text -> Map Int Waiting -> Owner
ownerOf path message sent = case seqNo of
  Just n -> maybe Stranger (owner n) (Map.lookup n sameName)
  Nothing -> case Map.toList sameName of
    [] -> Stranger
    [(n, w)] -> owner n w
    several@((oldest, _) : _) -> if any (isJust . (.box) . snd) several then Unclear else Late oldest
 where
  sameName = Map.filter ((== path) . (.path)) sent
  owner n = maybe (Late n) Owner . (.box)
  seqNo = message >>= lookupParam "SEQUENCE" . decodeQuery >>= readMaybe . T.unpack
