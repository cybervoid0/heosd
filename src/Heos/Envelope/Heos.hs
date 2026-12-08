module Heos.Envelope.Heos (
  -- * Raw envelope, as decoded from JSON
  Envelope (..),
  HeosHeader (..),
  HeosResult (..),

  -- * Classified envelope
  IncomingEnvelope (..),
  findError,
  HeosEvent (..),
  classifyEnvelope,

  -- * Reading a reply
  decodePayload,
  fromMessage,
  getAccount,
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

data HeosEvent = HeosEvent
  { name :: Text
  , params :: [UrlParam]
  }
  deriving (Show, Eq)

data IncomingEnvelope
  = IncomingEvent HeosEvent Envelope
  | IncomingPending Envelope
  | IncomingResponse Envelope
  deriving (Show, Eq)

classifyEnvelope :: Envelope -> IncomingEnvelope
classifyEnvelope env
  -- stripPrefix полезная функция, надо запомнить: удаляет префикс из текста и
  -- возвращает то что осталось
  | Just name <- T.stripPrefix "event/" env.heos.command = IncomingEvent (HeosEvent name (maybe [] decodeQuery env.heos.message)) env
  | isPending = IncomingPending env
  | otherwise = IncomingResponse env
 where
  isPending = UrlFlag "command under process" `elem` decodeQuery msg
  msg = fromMaybe "" env.heos.message

-- the payload of a reply, decoded into whatever the operation returns
decodePayload :: (FromJSON a) => Envelope -> Either CommandError a
decodePayload env = case env.payload of
  Nothing -> Left (Unreadable "reply without payload")
  Just v -> first (Unreadable . T.pack) (parseEither parseJSON v)

-- a value from the reply's message: "pid=…&key=15" -> 15
fromMessage :: Text -> (Text -> Maybe a) -> Envelope -> Either CommandError a
fromMessage key parse env = maybe (Left unreadable) Right res
 where
  res = env.heos.message >>= lookupParam key . decodeQuery >>= parse
  unreadable = Unreadable ("no " <> key <> " in " <> T.pack (show env.heos.message))

getAccount :: Envelope -> Maybe Account
getAccount env = Account <$> (env.heos.message >>= (go . decodeQuery))
 where
  go params = guard (lookupFlag "signed_in" params) >> lookupParam "un" params
