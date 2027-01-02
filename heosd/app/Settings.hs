module Settings (loadSettings, AppSettings (..)) where

import Control.Applicative ((<|>))
import Control.Retry (capDelay, exponentialBackoff)
import Data.Functor ((<&>))
import Data.IP (toHostAddress)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Yaml (decodeFileEither, prettyPrintParseException)
import Heos (
  DeviceParams (..),
  HeosParams (..),
  Logger (..),
  Severity (..),
  defaultParams,
  newLogger,
  toMicros,
 )

import Heosd.Config (Address (..), Config (..), DeviceConfig (..), McpConfig (..), RetryConfig (..), Seconds (..), ServerConfig (..), Volume (..), emptyConfig)
import Heosd.Mcp (HeosToolSettings (..), defaultMcpSettings)
import Heosd.Service (DefaultService, keptIn)
import MCP.Server (HttpConfig (..), defaultHttpConfig)
import System.Directory (XdgDirectory (XdgConfig, XdgState), doesFileExist, getXdgDirectory)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO (stderr)

data AppSettings = AppSettings
  { deviceParams :: DeviceParams
  , httpConfig :: HttpConfig
  , toolSettings :: HeosToolSettings
  , defaultService :: DefaultService
  }

configPath :: IO FilePath
configPath = (</> "config.yaml") <$> getXdgDirectory XdgConfig "heosd"

-- The choice of the user is not their config: heosd writes it by itself.
servicePath :: IO FilePath
servicePath = (</> "service") <$> getXdgDirectory XdgState "heosd"

data ConfigLocation = DefaultParams | UserDefined FilePath

loadConfig :: FilePath -> IO (Config, ConfigLocation)
loadConfig fp = do
  exists <- doesFileExist fp
  if not exists
    then pure (emptyConfig, DefaultParams)
    else decodeFileEither fp >>= \eitherConfig -> either (die . prettyPrintParseException) (\config -> pure (config, UserDefined fp)) eitherConfig

fromConfig :: Config -> Logger -> DeviceParams
fromConfig cfg logger =
  devParams
    { heos =
        devParams.heos
          { commandTimeout = maybe devParams.heos.commandTimeout getSeconds (dev >>= (.commandTimeout))
          , heartbeatDelay = maybe devParams.heos.heartbeatDelay getSeconds (dev >>= (.heartbeatDelay))
          , retryPolicy = maybe devParams.heos.retryPolicy getRetryPolicy (dev >>= (.retry))
          , account = cfg.account <|> devParams.heos.account
          , playerName = dev >>= (.playerName)
          , address = ((dev >>= (.address)) <&> toHostAddress . (.ipv4)) <|> devParams.heos.address
          }
    , avr = if avrEnabled then devParams.avr else Nothing
    }
 where
  -- AVR is disabled only if it was explicitly marked as False in config
  avrEnabled = fromMaybe True (cfg.device >>= (.avr))
  devParams = defaultParams logger
  dev = cfg.device
  getRetryPolicy (RetryConfig base cap) = capDelay (micros cap) $ exponentialBackoff (micros base)
  micros = toMicros . getSeconds

serverConfig :: Config -> HttpConfig
serverConfig cfg =
  let srv = cfg.mcp >>= (.server)
   in defaultHttpConfig
        { httpPort = fromMaybe defaultHttpConfig.httpPort (srv >>= (.port))
        , httpHost = maybe defaultHttpConfig.httpHost T.unpack (srv >>= (.host))
        , -- A request with an Origin header, which a browser sends, gets 403. One
          -- without it, from Claude Code or curl, goes through. So a web page
          -- cannot reach the daemon.
          httpAllowedOrigins = Just []
        }

getToolSettings :: Config -> HeosToolSettings
getToolSettings cfg =
  HeosToolSettings
    { maxVolume = maybe def.maxVolume getVol (cfg.mcp >>= (.maxVolume))
    , searchResAmount = fromMaybe def.searchResAmount (cfg.mcp >>= (.searchResAmount))
    , timerEndsWithClient = def.timerEndsWithClient
    }
 where
  def = defaultMcpSettings

loadSettings :: IO AppSettings
loadSettings = do
  (config, cfgLocation) <- configPath >>= loadConfig
  let logLevel = fromMaybe Info config.logLevel
  logger <- newLogger stderr logLevel
  logConfig logger cfgLocation
  defaultService <- keptIn logger <$> servicePath
  pure $
    AppSettings
      { deviceParams = fromConfig config logger
      , httpConfig = serverConfig config
      , toolSettings = getToolSettings config
      , defaultService
      }
 where
  logConfig logger location = logger.logAt Info $ case location of
    UserDefined fp -> "Loaded config file: " <> show fp
    DefaultParams -> "Config file not found. Taking default params"
