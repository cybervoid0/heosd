-- |
-- Module      : Heos.Envelope.Heos
-- Description : What the device sends back
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- Every line from the device is a JSON object with a header and, for
-- some commands, a payload. This module reads it and tells replies from
-- events.
module Heos.Envelope.Heos (
  -- * The line as received
  Envelope (..),
  HeosHeader (..),
  HeosResult (..),

  -- * Replies and events
  IncomingEnvelope (..),
  HeosEvent (..),
  eventPid,
  playerIn,
  classifyEnvelope,

  -- * Reading a reply
  decodePayload,
  fromMessage,
  getAccount,
  findError,
) where

import Control.Monad (guard)
import Data.Aeson.Types (FromJSON (..), Options (..), Value, defaultOptions, genericParseJSON, parseEither)
import Data.Bifunctor (Bifunctor (first))
import Data.Char (toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Heos.Error (CommandError (..))
import Heos.Types.Player (PlayerId (..))
import Heos.Types.System (Account (..))
import Heos.Url (UrlParam (UrlFlag), decodeQuery, lookupFlag, lookupParam)
import Text.Read (readMaybe)

-- Constructor names are matched in lower case: "success" is Success.
lowerTags :: Options
lowerTags = defaultOptions{constructorTagModifier = map toLower}

-- | Whether the device did what the command asked.
data HeosResult = Success | Fail deriving (Show, Eq, Generic)

instance FromJSON HeosResult where
  parseJSON = genericParseJSON lowerTags

-- | The header every line carries.
data HeosHeader = HeosHeader
  { command :: Text
  -- ^ The command answered, such as @player\/get_volume@, or the event,
  --   such as @event\/player_volume_changed@.
  , result :: Maybe HeosResult
  -- ^ Absent in events.
  , message :: Maybe Text
  -- ^ A query string with the parameters of the reply or the event.
  }
  deriving (Show, Eq, Generic)

instance FromJSON HeosHeader

-- | One line from the device.
data Envelope = Envelope
  { heos :: HeosHeader
  , payload :: Maybe Value
  -- ^ The data of the reply, for the commands that return some.
  , options :: Maybe [Value]
  }
  deriving (Show, Eq, Generic)

instance FromJSON Envelope

-- | Something that happened on the device, reported without being
--   asked.
data HeosEvent = HeosEvent
  { name :: Text
  -- ^ The event without its prefix, such as @player_volume_changed@.
  , params :: [UrlParam]
  -- ^ Its parameters, such as the player and the new level.
  }
  deriving (Show, Eq)

-- | The player an event is about; Nothing for an event that names none.
eventPid :: HeosEvent -> Maybe PlayerId
eventPid event = playerIn event.params

-- | The player that parameters name: @pid=1&level=15@ is about player 1.
playerIn :: [UrlParam] -> Maybe PlayerId
playerIn params = lookupParam "pid" params >>= fmap PlayerId . readMaybe . T.unpack

-- | What a line from the device is.
data IncomingEnvelope
  = -- | An event, with the line it came in.
    IncomingEvent HeosEvent Envelope
  | -- | A note that the command is still being worked on; the reply
    --   follows.
    IncomingPending Envelope
  | -- | The reply to a command.
    IncomingResponse Envelope
  deriving (Show, Eq)

-- | Tell what a line is: an event, a note that the reply is on its way,
--   or a reply.
classifyEnvelope :: Envelope -> IncomingEnvelope
classifyEnvelope env
  | Just name <- T.stripPrefix "event/" env.heos.command = IncomingEvent (HeosEvent name (maybe [] decodeQuery env.heos.message)) env
  | isPending = IncomingPending env
  | otherwise = IncomingResponse env
 where
  isPending = UrlFlag "command under process" `elem` decodeQuery msg
  msg = fromMaybe "" env.heos.message

-- | The payload of a reply, read as the type asked for. 'Unreadable'
--   when there is no payload or it does not fit.
decodePayload :: (FromJSON a) => Envelope -> Either CommandError a
decodePayload env = case env.payload of
  Nothing -> Left (Unreadable "reply without payload")
  Just v -> first (Unreadable . T.pack) (parseEither parseJSON v)

-- | One value from the message of a reply. Takes the key, how to read
--   the value, and the reply; 'Unreadable' when the key is absent or the
--   value does not read.
--
-- > fromMessage "level" readLevel reply  -- "pid=1&level=15" gives 15
fromMessage :: Text -> (Text -> Maybe a) -> Envelope -> Either CommandError a
fromMessage key parse env = maybe (Left unreadable) Right res
 where
  res = env.heos.message >>= lookupParam key . decodeQuery >>= parse
  unreadable = Unreadable ("no " <> key <> " in " <> T.pack (show env.heos.message))

-- | The account in the reply to an account command; 'Nothing' when
--   the device is signed out.
getAccount :: Envelope -> Maybe Account
getAccount env = Account <$> (env.heos.message >>= (go . decodeQuery))
 where
  go params = guard (lookupFlag "signed_in" params) >> lookupParam "un" params

-- | The error in the message of a failed reply.
--
-- > findError "eid=2&text=ID Not Valid" == Refused (Just 2) (Just "ID Not Valid")
-- > findError "eid=12&text=System error&syserrno=-1061" == NotSignedIn
findError :: Text -> CommandError
findError msg
  | eid == Just 8 || (eid == Just 12 && maybe False (`elem` accountTrouble) (number "syserrno")) = NotSignedIn
  | otherwise = Refused eid (lookupParam "text" params)
 where
  eid = number "eid"
  -- The service is not registered, the user is not logged in, and the service
  -- does not accept the account (two of them). Section 6 of the specification.
  accountTrouble = [-1061, -1063, -1201, -1232]
  number key = lookupParam key params >>= readMaybe . T.unpack :: Maybe Int
  params = decodeQuery msg
