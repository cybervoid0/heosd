module Heos.Envelope.Heos (
  -- * Raw envelope, as decoded from JSON
  Envelope (..),
  HeosHeader (..),
  HeosResult (..),

  -- * Classified envelope
  IncomingEnvelope (..),
  HeosOutcome (..),
  findError,
  HeosEvent (..),
  classifyEnvelope,

  -- * Reading a reply
  decodePayload,
  fromMessage,
  getAccount,
) where

import Control.Exception (throwIO)
import Control.Monad (guard)
import Data.Aeson.Types (FromJSON (..), Options (..), Value, defaultOptions, genericParseJSON, parseEither)
import Data.Char (toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Heos.Error (CommandError (..))
import Heos.Types.System (Account (..))
import Heos.Url (UrlParam (UrlFlag), decodeQuery, lookupFlag, lookupParam)
import Text.Read (readMaybe)

findError :: Text -> CommandError
findError msg = Refused eid text
 where
  params = decodeQuery msg
  eidTxt = fromMaybe "" (lookupParam "eid" params)
  eid = readMaybe (T.unpack eidTxt) :: Maybe Int
  text = lookupParam "text" params

lowerTags :: Options
lowerTags = defaultOptions{constructorTagModifier = map toLower}

data HeosResult = Success | Fail deriving (Show, Eq, Generic)
instance FromJSON HeosResult where
  -- parse "success" as Success and "fail" to Fail
  parseJSON = genericParseJSON lowerTags

data HeosHeader = HeosHeader
  { command :: Text
  , result :: Maybe HeosResult
  , message :: Maybe Text
  }
  deriving (Show, Eq, Generic)
instance FromJSON HeosHeader

data Envelope = Envelope
  { heos :: HeosHeader
  , payload :: Maybe Value
  , options :: Maybe [Value]
  }
  deriving (Show, Eq, Generic)

instance FromJSON Envelope

data HeosOutcome = Succeeded | Failed CommandError deriving (Show, Eq)

data HeosEvent = HeosEvent
  { name :: Text
  , params :: [UrlParam]
  }
  deriving (Show, Eq)

data IncomingEnvelope
  = IncomingEvent HeosEvent Envelope
  | IncomingPending Envelope
  | IncomingResponse HeosOutcome Envelope
  deriving (Show, Eq)

classifyEnvelope :: Envelope -> IncomingEnvelope
classifyEnvelope env
  -- stripPrefix полезная функция, надо запомнить: удаляет префикс из текста и
  -- возвращает то что осталось
  | Just name <- T.stripPrefix "event/" env.heos.command = IncomingEvent (HeosEvent name (maybe [] decodeQuery env.heos.message)) env
  | isPending = IncomingPending env
  | otherwise = IncomingResponse outcome env
 where
  isPending = UrlFlag "command under process" `elem` decodeQuery msg
  msg = fromMaybe "" env.heos.message
  outcome = case env.heos.result of
    Just Fail -> Failed $ findError msg
    _ -> Succeeded

-- the payload of a reply, decoded into whatever the operation returns
decodePayload :: (FromJSON a) => Envelope -> IO a
decodePayload env = case env.payload of
  Nothing -> throwIO (Unreadable "reply without payload")
  Just v -> either (throwIO . Unreadable . T.pack) pure (parseEither parseJSON v)

-- a value from the reply's message: "pid=…&key=15" -> 15
fromMessage :: Text -> (Text -> Maybe a) -> Envelope -> IO a
fromMessage key parse env = maybe unreadable pure $ env.heos.message >>= lookupParam key . decodeQuery >>= parse
 where
  unreadable = throwIO (Unreadable ("no " <> key <> " in " <> T.pack (show env.heos.message)))

getAccount :: Envelope -> Maybe Account
getAccount env = Account <$> (env.heos.message >>= (go . decodeQuery))
 where
  go params = guard (lookupFlag "signed_in" params) >> lookupParam "un" params
