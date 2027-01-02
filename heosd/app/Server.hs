{-# LANGUAGE TemplateHaskell #-}

module Server (serve, ServeMode (..)) where

import Control.Concurrent (newMVar)
import Heos
import Heosd.Mcp
import MCP.Server
import MCP.Server.Derive
import Settings (AppSettings (..))

-- | How the agent talks to the daemon: Stdio when the client starts it
--   itself, Http when it already runs and listens on a port.
data ServeMode = Stdio | Http

serve :: ServeMode -> AppSettings -> IO ()
serve mode AppSettings{deviceParams, httpConfig, toolSettings, defaultService} = do
  timer <- newMVar Nothing
  withSupervised deviceParams $ \getDevice ->
    let settings = toolSettings{timerEndsWithClient = case mode of Stdio -> True; Http -> False}
        handle = handleTool deviceParams.heos.logger settings defaultService getDevice timer
        handlers = noHandlers{tools = Just $(deriveToolHandlerWithDescription ''HeosTool 'handle descriptions)}
     in case mode of
          Stdio -> runMcpServerStdio serverInfo handlers
          Http -> runMcpServerHttpWithConfig httpConfig serverInfo handlers
