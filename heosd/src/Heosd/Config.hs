module Heosd.Config (
  Config (..),
  emptyConfig,
  ServerConfig (..),
  DeviceConfig (..),
  RetryConfig (..),
  Address (..),
  Volume (..),
  Seconds (..),
  McpConfig (..),
) where

import Data.Aeson (Value (Null), defaultOptions, genericParseJSON, withText)
import Data.IP (IPv4)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime)
import Data.Yaml (FromJSON (..))
import GHC.Generics (Generic)
import Heos.Logger (Severity)
import Heos.Types (Credentials)
import Text.Read (readMaybe)

newtype Address = Address {ipv4 :: IPv4} deriving (Show, Eq)

instance FromJSON Address where
  parseJSON = withText "Address" $ \t ->
    maybe (fail ("not an IPv4 address: " <> show t)) (pure . Address) (readMaybe (T.unpack t))

-- | What the daemon reads from its YAML file. Every section is optional:
--   an empty file is a valid config, and the defaults live in code
--   ('Heos.Device.defaultParams'), not here.
data Config = Config
  { mcp :: Maybe McpConfig
  , device :: Maybe DeviceConfig
  , account :: Maybe Credentials
  -- ^ the HEOS account for sign_in; without it streaming services are off
  , logLevel :: Maybe Severity
  }
  deriving (Show, Eq, Generic)

-- | Nothing set: the defaults.
emptyConfig :: Config
emptyConfig = Config{mcp = Nothing, device = Nothing, account = Nothing, logLevel = Nothing}

-- | YAML reads an empty file, and one where every line is commented out, as
--   @null@.
instance FromJSON Config where
  parseJSON Null = pure emptyConfig
  parseJSON v = genericParseJSON defaultOptions v

-- | Where the MCP server listens.
data ServerConfig = ServerConfig
  { host :: Maybe Text
  , port :: Maybe Int
  }
  deriving (Show, Eq, Generic)

instance FromJSON ServerConfig

newtype Volume = Volume {getVol :: Int} deriving (Show, Eq)
instance FromJSON Volume where
  parseJSON v = do
    vol <- parseJSON v
    if vol >= 0 && vol <= 80
      then pure (Volume vol)
      else fail "Volume should fit in range [0..80]"

-- | A length of time in the config: a positive number of seconds,
--   fractions allowed. @30@ is fine, @0@ and @-5@ are refused: a zero
--   @heartbeatDelay@ would send heartbeats without a pause, a negative
--   @commandTimeout@ would wait for a reply for ever.
newtype Seconds = Seconds {getSeconds :: NominalDiffTime} deriving (Show, Eq)

instance FromJSON Seconds where
  parseJSON v = do
    duration <- parseJSON v
    if duration > 0
      then pure (Seconds duration)
      else fail ("expected a positive number of seconds, got " <> show duration)

data McpConfig = McpConfig
  { server :: Maybe ServerConfig
  , maxVolume :: Maybe Volume
  , searchResAmount :: Maybe Int
  }
  deriving (Show, Eq, Generic)
instance FromJSON McpConfig

-- | What differs about the device from one home to the next. Protocol
--   constants (the HEOS port, the line limit) are not here on purpose.
data DeviceConfig = DeviceConfig
  { playerName :: Maybe Text
  -- ^ The player to control, by its name in the HEOS app, such as
  --   @Kitchen@, in any letter case. 'Nothing' takes the first one.
  , address :: Maybe Address
  -- ^ skip discovery and connect here
  , commandTimeout :: Maybe Seconds
  , heartbeatDelay :: Maybe Seconds
  , retry :: Maybe RetryConfig
  , avr :: Maybe Bool
  }
  deriving (Show, Eq, Generic)

instance FromJSON DeviceConfig

-- | Exponential backoff between connection attempts, in seconds.
data RetryConfig = RetryConfig
  { base :: Seconds
  , cap :: Seconds
  }
  deriving (Show, Eq, Generic)

instance FromJSON RetryConfig
